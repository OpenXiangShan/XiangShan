import csv
import hashlib
import json
import subprocess
import sys
import tempfile
from pathlib import Path
from types import SimpleNamespace

import pytest

from env.funcov.registry import toffee_bin_id

import env.runtime.fixtures as fixtures_module
import env.funcov.recorder as functional_coverage_module
from env.funcov import (
    CFVEC_SAMPLER_BIN_KEYS,
    IFU_CFVEC_SAMPLER_BIN_KEYS,
    sample_cfvec_coverage,
)
from env.funcov.py.ftq.sampler import (
    TWO_FETCH_COVERPOINTS,
    TWO_FETCH_SAMPLER_BIN_KEYS,
    _TWO_FETCH_SIGNALS,
    sample_two_fetch_coverage,
)
from env.funcov.py.ftq.two_fetch_funcov import _tf_ptr_at_or_after, _tf_read
from env.funcov.py.ifu.cfvec_toffee import IfuCfvecToffeeCoverage
from env.support.pc_utils import fold_pc
from env.funcov.py.ftq.checker_funcov import (
    COVERAGE_GROUPS as CHECKER_COVERAGE_GROUPS,
    SAMPLER_BIN_KEYS as CHECKER_SAMPLER_BIN_KEYS,
)
from env.funcov.py.ftq.ftq_request_funcov import (
    COVERAGE_GROUPS as REQUEST_COVERAGE_GROUPS,
    SAMPLER_BIN_KEYS as REQUEST_SAMPLER_BIN_KEYS,
)
from env.funcov.py.ftq.ifu_delivery_funcov import (
    COVERAGE_GROUPS as IFU_DELIVERY_COVERAGE_GROUPS,
    SAMPLER_BIN_KEYS as IFU_DELIVERY_SAMPLER_BIN_KEYS,
)
from env.funcov.py.ftq.mainpipe_funcov import (
    COVERAGE_GROUPS as MAINPIPE_COVERAGE_GROUPS,
    SAMPLER_BIN_KEYS as MAINPIPE_SAMPLER_BIN_KEYS,
)
from env.funcov.py.ftq.waylookup_funcov import (
    COVERAGE_GROUPS as WAYLOOKUP_COVERAGE_GROUPS,
    SAMPLER_BIN_KEYS as WAYLOOKUP_SAMPLER_BIN_KEYS,
)
from env.funcov.py.icache import (
    ICACHE_MISSUNIT_SAMPLER_BIN_KEYS,
    ICACHE_MAINPIPE_SAMPLER_BIN_KEYS,
    ICACHE_PREFETCHPIPE_SAMPLER_BIN_KEYS,
    ICACHE_WAYLOOKUP_SAMPLER_BIN_KEYS,
    ICACHE_HITMISS_SAMPLER_BIN_KEYS,
)
from env.runtime.artifact_provenance import load_frontend_build_manifest, write_frontend_build_manifest
from env.funcov.runtime_context import (
    FUNCTIONAL_COVERAGE_SAMPLER_BIN_KEYS,
    FrontendFuncovSampleHub,
    current_funcov_sampler_sha256,
    current_verification_environment_sha256,
    default_pilot_csv_path,
    funcov_sampler_paths,
)
from env.funcov.toffee_bridge import ToffeeCoverageSink
from env.runtime.pylib import frontend_offset_path
from tools.backannotate_funcov import (
    PilotBin,
    _current_sampler_sha256,
    _target_matches,
    backannotate,
    load_artifacts,
    load_pilot,
    validate_mapping,
)
from tools.backannotate_funcov import build_artifact_audit


def _repo_root() -> Path:
    return Path(__file__).resolve().parents[7]


def _frontend_root() -> Path:
    return Path(__file__).resolve().parents[3]


class _Signal:
    def __init__(self, value=0):
        self.value = int(value)


class _FakeDut:
    def __init__(self):
        self.cfvec_pcs = {}

    def set(self, name, value):
        signal = getattr(self, str(name), None)
        if signal is None:
            signal = _Signal()
            setattr(self, str(name), signal)
        signal.value = int(value)

    def set_key(self, key, value):
        self.set(_TWO_FETCH_SIGNALS[str(key)][0], value)



@pytest.mark.parametrize("key", [
    "ftq_valid", "ftq_ready", "ftq_req1_valid", "ftq_req0_start",
    "ftq_req1_start", "ftq_req0_ftq_flag", "ftq_req0_ftq_value",
    "ftq_req1_ftq_flag", "ftq_req1_ftq_value", "ftq_req0_end",
    "ftq_req1_end", "ftq_req0_exception", "way_req1_valid", "way_out_valid",
    "way_out_ready",
])
@pytest.mark.parametrize("native,shadow", [(0, 1), (1, 0), (None, 1)])
def test_ftq_ingress_reads_live_signal_not_toggle(tmp_path, key, native, shadow):
    recorder, _env, dut = _make_recorder(tmp_path)
    name = _TWO_FETCH_SIGNALS[key][0]
    assert name.startswith("inner_icache.io_fromFtq_toMainPipe_")
    shadow_name = "Frontend_top.Frontend.inner_icache.__Vtogcov__" + name.removeprefix("inner_icache.")
    dut.set(shadow_name, shadow)
    if native is not None:
        dut.set(name, native)
    assert _tf_read(recorder, key) == native


@pytest.mark.parametrize("key,shadow", [
    ("prefetch_valid", "Frontend_top.Frontend.inner_icache.__Vtogcov__io_fromFtq_toPrefetch_valid"),
    ("prefetch_ready", "Frontend_top.Frontend.inner_icache.__Vtogcov__io_fromFtq_toPrefetch_ready"),
    ("way_real_two", "Frontend_top.Frontend.inner_icache.__Vtogcov__io_toFtq_fromMainPipe_realTwoFetchValid"),
])
@pytest.mark.parametrize("native,old", [(0, 1), (1, 0), (None, 1)])
def test_prefetch_and_real_two_read_current_signal(tmp_path, key, shadow, native, old):
    recorder, _env, dut = _make_recorder(tmp_path)
    dut.set(shadow, old)
    if native is not None:
        dut.set_key(key, native)
    assert _tf_read(recorder, key) == native

def _set_raw_two_fetch_window(dut, first_size: int) -> None:
    base = "Frontend_top.Frontend.inner_ifu.instrBoundary.io_resp_rawInstrVec_"
    for index in range(32):
        dut.set(f"{base}{index}_valid", int(index in (0, first_size)))
        dut.set(f"{base}{index}_data", 0)
        dut.set(f"{base}{index}_isRvc", 0)
        dut.set(f"{base}{index}_blockSel", int(index >= first_size))
        dut.set(f"{base}{index}_isCrossBlockInstr", 0)
        dut.set(f"{base}{index}_startOffset", 0)


def _set_dual_ibuffer_entries(dut, first_tag: tuple[int, int], second_tag: tuple[int, int]) -> None:
    base = "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_bits_"
    dut.set(f"{base}enqEnable", 0b11)
    for slot, (flag, value) in enumerate((first_tag, second_tag)):
        pc = 0x80000000 + 4 * slot
        dut.set(f"{base}foldpc_{slot}", fold_pc(pc))
        dut.set(
            f"Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_{slot}_addr",
            pc >> 1,
        )
        dut.set(f"{base}isRvc_{slot}", 0)
        dut.set(f"{base}ftqPtr_{slot}_flag", flag)
        dut.set(f"{base}ftqPtr_{slot}_value", value)


class _Memory:
    def __init__(self):
        self._bytes = {}

    def write16(self, address, value):
        for offset in range(2):
            self._bytes[int(address) + offset] = (int(value) >> (8 * offset)) & 0xFF

    def read_u8(self, address):
        return self._bytes.get(int(address), 0)

    @staticmethod
    def is_mmio(_addr):
        return False


def _set_cfvec_entries(dut, entries):
    for slot in range(8):
        base = f"io_backend_cfVec_{slot}_"
        dut.set(base + "valid", 0)
        for cause in (1, 2, 12, 19, 20):
            dut.set(base + f"bits_exceptionVec_{cause}", 0)
    for slot, pc, is_rvc, instr in entries:
        base = f"io_backend_cfVec_{int(slot)}_"
        dut.set(base + "valid", 1)
        dut.set(base + "bits_foldpc", fold_pc(pc))
        dut.cfvec_pcs[int(slot)] = int(pc)
        dut.set(base + "bits_isRvc", is_rvc)
        dut.set(base + "bits_instr", instr)
        dut.set(base + "bits_ftqPtr_flag", 0)
        dut.set(base + "bits_ftqPtr_value", int(slot))


def _eligible_provenance():
    def file_sha256(path):
        return hashlib.sha256(Path(path).read_bytes()).hexdigest()

    definitions_sha256 = hashlib.sha256(b"[]").hexdigest()
    sampler_sha256 = current_funcov_sampler_sha256()
    verification_env_sha256 = current_verification_environment_sha256()
    values = {
        key: "b" * 64
        for key in (
            "dut_build_sha256",
            "dut_python_extension_sha256",
            "generated_rtl_sha256",
            "registry_sha256",
            "sampler_sha256",
            "verification_env_sha256",
            "signal_contract_sha256",
            "build_manifest_sha256",
            "compatibility_signature",
            "build_config",
            "toolchain",
        )
    }
    values["registry_sha256"] = file_sha256(default_pilot_csv_path())
    values["definitions_sha256"] = definitions_sha256
    values["sampler_sha256"] = sampler_sha256
    values["sampler_domains"] = ["all"]
    values["verification_env_sha256"] = current_verification_environment_sha256()
    values["simulator"] = "verilator"
    values["dut_source_sha"] = "a" * 40
    values["implementation_sha"] = "a" * 40
    values["design_baseline_sha"] = "a" * 40
    values["source_sha_override"] = False
    values["source_delta_sha256"] = hashlib.sha256(b"").hexdigest()
    values["source_delta_files"] = []
    values["source_delta_policy"] = "none"
    values["build_config"] = "frontend-test"
    values["toolchain"] = "python-test"
    values["build_manifest_status"] = "valid"
    return _resign_provenance(values)


def _resign_provenance(values):
    compatibility_fields = (
        "simulator",
        "dut_source_sha",
        "implementation_sha",
        "design_baseline_sha",
        "source_sha_override",
        "source_delta_sha256",
        "source_delta_files",
        "source_delta_policy",
        "dut_build_sha256",
        "dut_python_extension_sha256",
        "generated_rtl_sha256",
        "registry_sha256",
        "sampler_sha256",
        "sampler_domains",
        "verification_env_sha256",
        "signal_contract_sha256",
        "build_config",
        "toolchain",
    )
    values["compatibility_signature"] = hashlib.sha256(
        json.dumps(
            {field: values[field] for field in compatibility_fields},
            sort_keys=True,
            separators=(",", ":"),
        ).encode("utf-8")
    ).hexdigest()
    return values


def _unit_artifact_root() -> Path:
    return Path(tempfile.gettempdir()) / "frontend-funcov-unit"


def _eligible_artifact_paths(run_id, stem="case"):
    artifact_root = _unit_artifact_root() / str(run_id)
    waveform_path = artifact_root / "waveforms" / f"{stem}.fst"
    line_coverage_path = artifact_root / "coverage" / f"{stem}.dat"
    waveform_path.parent.mkdir(parents=True, exist_ok=True)
    line_coverage_path.parent.mkdir(parents=True, exist_ok=True)
    waveform_path.write_bytes(b"fst")
    line_coverage_path.write_bytes(b"coverage")
    return {
        "source_csv": str(default_pilot_csv_path()),
        "definitions": [],
        "waveform_path": str(waveform_path),
        "line_coverage_path": str(line_coverage_path),
    }


def _eligible_run(
    run_id,
    *,
    outcome="passed",
    exit_code=0,
    checker=None,
):
    artifact_root = _unit_artifact_root() / str(run_id)
    testcase_path = artifact_root / "inputs" / "test_case.py"
    case_log_path = artifact_root / "logs" / "case.log"
    funcov_path = artifact_root / "funcov" / "case.funcov.json"
    testcase_path.parent.mkdir(parents=True, exist_ok=True)
    case_log_path.parent.mkdir(parents=True, exist_ok=True)
    funcov_path.parent.mkdir(parents=True, exist_ok=True)
    testcase_path.write_text("def test_case():\n    pass\n", encoding="utf-8")
    case_log_path.write_text("", encoding="utf-8")
    funcov_path.write_text("{}\n", encoding="utf-8")
    return {
        "run_id": str(run_id),
        "pytest_outcome": str(outcome),
        "exit_code": int(exit_code),
        "checker": checker or {"status": "pass", "error_count": 0, "errors": []},
        "testcase_nodeid": "tests/test_case.py::test_case",
        "testcase_path": str(testcase_path),
        "testcase_sha256": hashlib.sha256(testcase_path.read_bytes()).hexdigest(),
        "run_command": "pytest tests/test_case.py::test_case",
        "artifact_root": str(artifact_root),
        "case_log_path": str(case_log_path),
        "funcov_path": str(funcov_path),
        "seed": 1,
        "seeds": {"test": 1, "backend": 1, "icache": 1, "ptw": 1},
    }


def _make_recorder(tmp_path, *, target_bin_ids=None, target_tp_ids=None, target_testcases=None):
    dut = _FakeDut()
    env = SimpleNamespace(
        dut=dut,
        config=SimpleNamespace(backend=SimpleNamespace(ftq_size=64)),
        memory=_Memory(),
        observed_cfvec_pc=lambda slot: int(dut.cfvec_pcs[int(slot)]),
    )
    hub = FrontendFuncovSampleHub.from_pilot_csv(
        default_pilot_csv_path(),
        testcase_name="two_fetch_unit",
        artifact_tag="two_fetch_unit",
        output_dir=tmp_path,
        target_bin_ids=target_bin_ids,
        target_tp_ids=target_tp_ids,
        target_testcases=target_testcases,
    )
    hub.attach(env)
    sink = ToffeeCoverageSink.from_registry(default_pilot_csv_path())
    hub.attach_toffee_sink(sink)
    return hub, env, dut


def test_two_fetch_ftq_eligibility_and_pointer_bins(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("ftq_valid", 1)
    dut.set_key("ftq_ready", 1)
    dut.set_key("ftq_req1_valid", 1)
    dut.set_key("ftq_req0_start", 0x80000000)
    dut.set_key("ftq_req1_start", 0x80000020)
    dut.set_key("ftq_req0_end", 7)
    dut.set_key("ftq_req1_end", 7)
    dut.set_key("ftq_req0_exception", 0)
    dut.set_key("bpu_ptr_flag", 1)
    dut.set_key("bpu_ptr_value", 2)
    dut.set_key("fetch_ptr_flag", 0)
    dut.set_key("fetch_ptr_value", 62)
    dut.set_key("way_out_valid", 1)
    dut.set_key("way_out_ready", 1)
    dut.set_key("way_real_two", 1)
    dut.set_key("main_s0_fire", 1)

    sample_two_fetch_coverage(recorder, env, 1)
    assert recorder.key_hit("two_fetch_ftq_eligibility", "eligible_dual")

    dut.set_key("ftq_req1_valid", 0)
    dut.set_key("ftq_req1_start", 0x80001000)
    dut.set_key("bpu_ptr_value", 4)
    dut.set_key("fetch_ptr_flag", 1)
    dut.set_key("fetch_ptr_value", 0)
    sample_two_fetch_coverage(recorder, env, 2)

    assert recorder.key_hit("two_fetch_ftq_eligibility", "blocked_cross_page")
    assert recorder.key_hit("two_fetch_pointer_advance", "step_two")
    assert recorder.key_hit("two_fetch_pointer_advance", "wrap_step_two")


@pytest.mark.parametrize("pc_probe", ["valid", "missing_foldpc", "wrong_foldpc", "missing_aligned_pc"])
def test_two_fetch_s0_accept_preserves_redirect_owner_before_s1(tmp_path, pc_probe):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("ftq_valid", 1)
    dut.set_key("ftq_ready", 1)
    dut.set_key("ftq_req1_valid", 1)
    dut.set_key("main_s0_fire", 1)
    dut.set_key("ftq_req0_ftq_flag", 0)
    dut.set_key("ftq_req0_ftq_value", 20)
    dut.set_key("ftq_req1_ftq_flag", 0)
    dut.set_key("ftq_req1_ftq_value", 21)
    dut.set_key("backend_redirect", 0)
    dut.set_key("backend_redirect_target", 0)
    dut.set_key("to_ibuffer_valid", 0)
    dut.set_key("to_ibuffer_ready", 0)

    sample_two_fetch_coverage(recorder, env, 1)

    assert recorder._two_fetch_recent_inflight_tags == {
        "tags": ((0, 20), (0, 21)),
        "cycle": 1,
        "stage": "main_s0_accept",
        "has_miss": None,
        "pattern": None,
    }

    dut.set_key("ftq_valid", 0)
    dut.set_key("main_s0_fire", 0)
    dut.set_key("backend_redirect", 1)
    dut.set_key("backend_redirect_target", 0x80000100)
    sample_two_fetch_coverage(recorder, env, 2)

    assert recorder._two_fetch_redirect_pending["old_tags"] == ((0, 20), (0, 21))
    assert recorder._two_fetch_redirect_pending["target"] == 0x80000100

    dut.set_key("backend_redirect", 0)
    dut.set_key("to_ibuffer_valid", 1)
    dut.set_key("to_ibuffer_ready", 1)
    base = "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_bits_"
    dut.set(base + "enqEnable", 1)
    if pc_probe != "missing_aligned_pc":
        dut.set("Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_0_addr", 0x80000100 >> 1)
    if pc_probe != "missing_foldpc":
        dut.set(base + "foldpc_0", fold_pc(0x80000100) ^ int(pc_probe == "wrong_foldpc"))
    dut.set(base + "isRvc_0", 1)
    dut.set(base + "ftqPtr_0_flag", 0)
    dut.set(base + "ftqPtr_0_value", 21)
    sample_two_fetch_coverage(recorder, env, 3)

    if pc_probe != "valid":
        assert recorder._two_fetch_redirect_pending is None
        assert not recorder.key_hit("two_fetch_flush_flow", "backend_redirect_drops_inflight")
        assert any(item.get("event") == "two_fetch_redirect_payload_unverified" for item in recorder.risk_observations)
        dut.set("Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_0_addr", 0x80000100 >> 1)
        dut.set(base + "foldpc_0", fold_pc(0x80000100))
        sample_two_fetch_coverage(recorder, env, 4)
        assert not recorder.key_hit("two_fetch_flush_flow", "backend_redirect_drops_inflight")
        return

    assert recorder.key_hit(
        "two_fetch_flush_flow", "backend_redirect_drops_inflight"
    )
    detail = recorder.hit_detail_by_bin_id("BIN-540")
    assert detail is not None
    assert detail["evidence"][-1]["ftq_slot_reused"] is True
    assert not any(
        item.get("event") == "two_fetch_redirect_old_tag_delivery"
        for item in recorder.risk_observations
    )


def test_two_fetch_s0_accept_does_not_default_missing_ftq_tag(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("ftq_valid", 1)
    dut.set_key("ftq_ready", 1)
    dut.set_key("ftq_req1_valid", 1)
    dut.set_key("main_s0_fire", 1)
    dut.set_key("ftq_req0_ftq_flag", 0)
    dut.set_key("ftq_req0_ftq_value", 20)

    sample_two_fetch_coverage(recorder, env, 1)

    assert recorder._two_fetch_recent_inflight_tags is None
    assert any(
        item.get("event") == "two_fetch_s0_ftq_tag_unobservable"
        for item in recorder.risk_observations
    )


def test_two_fetch_redirect_rejects_reused_ftq_tag_at_wrong_pc(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    for key, value in (
        ("ftq_valid", 1),
        ("ftq_ready", 1),
        ("ftq_req1_valid", 1),
        ("main_s0_fire", 1),
        ("ftq_req0_ftq_flag", 0),
        ("ftq_req0_ftq_value", 20),
        ("ftq_req1_ftq_flag", 0),
        ("ftq_req1_ftq_value", 21),
        ("backend_redirect", 0),
        ("backend_redirect_target", 0),
        ("to_ibuffer_valid", 0),
        ("to_ibuffer_ready", 0),
    ):
        dut.set_key(key, value)
    sample_two_fetch_coverage(recorder, env, 1)

    dut.set_key("ftq_valid", 0)
    dut.set_key("main_s0_fire", 0)
    dut.set_key("backend_redirect", 1)
    dut.set_key("backend_redirect_target", 0x80000100)
    sample_two_fetch_coverage(recorder, env, 2)

    dut.set_key("backend_redirect", 0)
    dut.set_key("to_ibuffer_valid", 1)
    dut.set_key("to_ibuffer_ready", 1)
    base = "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_bits_"
    dut.set(base + "enqEnable", 1)
    dut.set("Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_0_addr", 0x80000104 >> 1)
    dut.set(base + "foldpc_0", fold_pc(0x80000104))
    dut.set(base + "isRvc_0", 1)
    dut.set(base + "ftqPtr_0_flag", 0)
    dut.set(base + "ftqPtr_0_value", 21)
    sample_two_fetch_coverage(recorder, env, 3)

    assert not recorder.key_hit(
        "two_fetch_flush_flow", "backend_redirect_drops_inflight"
    )
    assert any(
        item.get("event") == "two_fetch_redirect_old_tag_delivery"
        for item in recorder.risk_observations
    )


@pytest.mark.parametrize(
    ("fetch_ptr", "s3_ftq_ptr", "expected"),
    [
        ((0, 10), (0, 9), True),
        ((0, 10), (0, 10), True),
        ((0, 10), (0, 11), False),
        ((1, 1), (0, 63), True),
        ((0, 63), (1, 0), False),
    ],
)
def test_two_fetch_bpu_s3_pointer_relation_matches_rtl(
    fetch_ptr, s3_ftq_ptr, expected
):
    assert _tf_ptr_at_or_after(fetch_ptr, s3_ftq_ptr) is expected


def test_two_fetch_bpu_s3_flush_marks_equal_fetch_pointer(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("ftq_valid", 1)
    dut.set_key("ftq_ready", 0)
    dut.set_key("ftq_req1_valid", 1)
    dut.set_key("fetch_ptr_flag", 0)
    dut.set_key("fetch_ptr_value", 10)
    dut.set_key("bpu_s3_flush", 0)
    dut.set_key("main_s0_fire", 0)

    sample_two_fetch_coverage(recorder, env, 1)

    dut.set_key("bpu_s3_flush", 1)
    dut.set_key("bpu_s3_flush_ptr_flag", 0)
    dut.set_key("bpu_s3_flush_ptr_value", 10)
    sample_two_fetch_coverage(recorder, env, 2)

    assert recorder.key_hit("two_fetch_flush_flow", "bpu_s3_drop_before_issue")


def test_two_fetch_bpu_s3_flush_does_not_mark_an_accepted_request(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("ftq_valid", 1)
    dut.set_key("ftq_ready", 0)
    dut.set_key("ftq_req1_valid", 1)
    dut.set_key("fetch_ptr_flag", 0)
    dut.set_key("fetch_ptr_value", 10)
    dut.set_key("bpu_s3_flush", 0)
    dut.set_key("main_s0_fire", 0)

    sample_two_fetch_coverage(recorder, env, 1)

    dut.set_key("bpu_s3_flush", 1)
    dut.set_key("bpu_s3_flush_ptr_flag", 0)
    dut.set_key("bpu_s3_flush_ptr_value", 10)
    dut.set_key("main_s0_fire", 1)
    sample_two_fetch_coverage(recorder, env, 2)

    assert not recorder.key_hit("two_fetch_flush_flow", "bpu_s3_drop_before_issue")
    assert any(
        item.get("event") == "bpu_s3_pending_dual_not_dropped_before_issue"
        for item in recorder.risk_observations
    )


def test_two_fetch_backend_exception_requires_observed_exception_signal(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("ftq_valid", 1)
    dut.set_key("ftq_ready", 1)
    dut.set_key("ftq_req1_valid", 0)
    dut.set_key("ftq_req0_start", 0x40000000)
    dut.set_key("ftq_req1_start", 0x40000010)
    dut.set_key("ftq_req0_end", 7)
    dut.set_key("ftq_req1_end", 7)
    dut.set_key("ftq_req0_exception", 0)
    dut.set_key("bpu_ptr_flag", 0)
    dut.set_key("bpu_ptr_value", 8)
    dut.set_key("fetch_ptr_flag", 0)
    dut.set_key("fetch_ptr_value", 0)

    sample_two_fetch_coverage(recorder, env, 1)
    assert not recorder.key_hit("two_fetch_ftq_eligibility", "blocked_backend_exception")

    dut.set_key("ftq_req0_exception", 1)
    sample_two_fetch_coverage(recorder, env, 2)
    assert recorder.key_hit("two_fetch_ftq_eligibility", "blocked_backend_exception")


def test_two_fetch_size_uses_endposition_and_start_address(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("ftq_valid", 1)
    dut.set_key("ftq_ready", 1)
    dut.set_key("ftq_req1_valid", 0)
    dut.set_key("ftq_req0_end", 20)
    dut.set_key("ftq_req1_end", 20)
    dut.set_key("ftq_req0_exception", 0)
    dut.set_key("bpu_ptr_flag", 0)
    dut.set_key("bpu_ptr_value", 8)
    dut.set_key("fetch_ptr_flag", 0)
    dut.set_key("fetch_ptr_value", 0)

    # endPosition is relative to a 32 B-aligned block, not to startVAddr.
    # With halfword start offsets of 15, both requests have size six.
    dut.set_key("ftq_req0_start", 0x4000000F)
    dut.set_key("ftq_req1_start", 0x4000000F)
    sample_two_fetch_coverage(recorder, env, 1)
    assert not recorder.key_hit("two_fetch_ftq_eligibility", "blocked_size")

    dut.set_key("ftq_req0_start", 0x40000000)
    dut.set_key("ftq_req1_start", 0x40000000)
    sample_two_fetch_coverage(recorder, env, 2)
    assert recorder.key_hit("two_fetch_ftq_eligibility", "blocked_size")


def test_two_fetch_cross_page_uses_active_ftq_entries_when_request_probe_is_absent(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("ftq_valid", 1)
    dut.set_key("ftq_ready", 1)
    dut.set_key("ftq_req1_valid", 0)
    dut.set_key("ftq_req0_end", 7)
    dut.set_key("ftq_req1_end", 7)
    dut.set_key("ftq_req0_exception", 0)
    dut.set_key("bpu_ptr_flag", 0)
    dut.set_key("bpu_ptr_value", 8)
    dut.set_key("fetch_ptr_flag", 0)
    dut.set_key("fetch_ptr_value", 0)
    dut.set("Frontend_top.Frontend.inner_ftq.entryQueue_0_startPc_addr", 0x80000FFE)
    dut.set("Frontend_top.Frontend.inner_ftq.entryQueue_1_startPc_addr", 0x80001000)

    sample_two_fetch_coverage(recorder, env, 1)

    assert recorder.key_hit("two_fetch_ftq_eligibility", "blocked_cross_page")


def test_two_fetch_waylookup_ifu_and_delivery_bins(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("way_req1_valid", 1)
    dut.set_key("way_out_valid", 1)
    dut.set_key("way_out_ready", 1)
    dut.set_key("way_real_two", 1)
    dut.set_key("ifu_valid", 1)
    dut.set_key("ifu_ready", 1)
    dut.set_key("ifu_req1_valid", 1)
    dut.set_key("ifu_req0_size", 8)
    dut.set_key("main_s0_fire", 1)
    _set_raw_two_fetch_window(dut, first_size=8)
    dut.set_key("ifu_second_valid", 1)
    dut.set_key("ifu_s2_valid", 1)
    dut.set_key("to_ibuffer_valid", 1)
    dut.set_key("to_ibuffer_ready", 1)
    dut.set_key("ifu_s2_ftq0_flag", 0)
    dut.set_key("ifu_s2_ftq0_value", 3)
    dut.set_key("ifu_s2_ftq1_flag", 0)
    dut.set_key("ifu_s2_ftq1_value", 4)
    _set_dual_ibuffer_entries(dut, (0, 3), (0, 4))

    sample_two_fetch_coverage(recorder, env, 3)

    assert recorder.key_hit("two_fetch_waylookup_result", "dual_served")
    assert recorder.key_hit("two_fetch_ifu_window", "dual_window")
    assert recorder.key_hit("two_fetch_ifu_source", "blocksel_switch")
    assert recorder.key_hit("two_fetch_delivery", "dual_fire")

    dut.set_key("way_real_two", 0)
    dut.set_key("way_num_valid", 2)
    dut.set_key("way_read_ptr_flag", 0)
    dut.set_key("way_read_ptr_value", 0)
    dut.set_key("way_exception_valid", 0)
    dut.set_key("way_exception_ptr_flag", 0)
    dut.set_key("way_exception_ptr_value", 0)
    for index in range(64):
        suffix = "" if index == 0 else f"_{index}"
        dut.set(f"Frontend_top.Frontend.inner_icache.wayLookup.entryUpdate_updated{suffix}", 0)
    for index in range(32):
        dut.set(f"Frontend_top.Frontend.inner_icache.wayLookup.entries_{index}_isMmio", 0)
    dut.set(
        "Frontend_top.Frontend.inner_icache.wayLookup.isDataSramReadConflict_reqReadInfo_1_1",
        1,
    )

    sample_two_fetch_coverage(recorder, env, 4)
    assert not recorder.key_hit("two_fetch_waylookup_block_reason", "data_bank_conflict")


def _set_cross_block_rvi_window(
    dut,
    env,
    *,
    raw_block_sel=0,
    expose_cross_flag=True,
):
    first_size = 8
    cross_index = first_size - 1
    start0 = 0x40000018
    start1 = start0 + first_size
    low_half = 0x0093
    high_half = 0x0010
    expected_data = low_half | (high_half << 16)

    dut.set_key("ifu_valid", 1)
    dut.set_key("ifu_ready", 1)
    dut.set_key("ifu_req1_valid", 1)
    dut.set_key("ifu_req0_size", first_size)
    dut.set_key("ifu_req0_start", start0)
    dut.set_key("ifu_req1_start", start1)
    base = "Frontend_top.Frontend.inner_ifu.instrBoundary.io_resp_rawInstrVec_"
    for index in range(32):
        dut.set(f"{base}{index}_valid", int(index in (0, cross_index, first_size + 1)))
        dut.set(f"{base}{index}_data", expected_data if index == cross_index else 0x00000013)
        dut.set(f"{base}{index}_isRvc", 0)
        dut.set(f"{base}{index}_blockSel", int(index >= first_size))
        dut.set(f"{base}{index}_isCrossBlockInstr", 0)
        dut.set(f"{base}{index}_startOffset", 31 if index == cross_index else index)
    dut.set(f"{base}{cross_index}_blockSel", raw_block_sel)
    if expose_cross_flag:
        dut.set(f"{base}{cross_index}_isCrossBlockInstr", 1)
    else:
        delattr(dut, f"{base}{cross_index}_isCrossBlockInstr")
    env.memory.write16((start0 + cross_index) << 1, low_half)
    env.memory.write16(start1 << 1, high_half)


def test_two_fetch_cross_block_rvi_keeps_raw_selector_and_uses_effective_owner(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    _set_cross_block_rvi_window(dut, env)

    sample_two_fetch_coverage(recorder, env, 1)

    assert recorder.key_hit("two_fetch_ifu_source", "blocksel_switch")
    assert recorder.key_hit("two_fetch_cross_block", "rvi_stitch")
    detail = recorder.hit_detail_by_bin_id("BIN-529")
    assert detail is not None
    assert detail["evidence"][-1]["raw_block_sel"] == 0
    assert detail["evidence"][-1]["is_cross_block_instr"] == 1
    assert detail["evidence"][-1]["effective_owner"] == 1


def test_two_fetch_cross_block_rvi_rejects_ownerized_raw_selector(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    _set_cross_block_rvi_window(dut, env, raw_block_sel=1)

    sample_two_fetch_coverage(recorder, env, 1)

    assert not recorder.key_hit("two_fetch_ifu_source", "blocksel_switch")
    assert not recorder.key_hit("two_fetch_cross_block", "rvi_stitch")


def test_two_fetch_cross_block_rvi_does_not_default_missing_cross_flag(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    _set_cross_block_rvi_window(dut, env, expose_cross_flag=False)

    sample_two_fetch_coverage(recorder, env, 1)

    assert not recorder.key_hit("two_fetch_cross_block", "rvi_stitch")
    assert any(
        item.get("event") == "raw_instr_cross_flag_unobservable"
        and 7 in item.get("indices", [])
        for item in recorder.risk_observations
    )


def test_waylookup_data_conflict_is_not_inferred_without_s0_bank_inputs(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("main_wli1_valid", 1)
    dut.set_key("main_wli0_is_mmio", 0)
    dut.set_key("main_wli1_is_mmio", 0)
    dut.set_key("main_wli0_itlb_exception", 0)
    dut.set_key("main_wli1_itlb_exception", 0)

    sample_two_fetch_coverage(recorder, env, 1)

    assert not recorder.key_hit("two_fetch_waylookup_block_reason", "data_bank_conflict")


def test_waylookup_empty_write_observation_is_not_gated_by_two_fetch(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("way_empty", 1)
    dut.set_key("way_write_ptr_flag", 0)
    dut.set_key("way_write_ptr_value", 0)

    sample_two_fetch_coverage(recorder, env, 1)

    dut.set_key("way_empty", 0)
    dut.set_key("way_write_ptr_value", 1)
    sample_two_fetch_coverage(recorder, env, 2)

    observations = [
        item
        for item in recorder.risk_observations
        if item.get("event") == "waylookup_empty_write_timing"
    ]
    assert any(item.get("empty") == 1 for item in observations)
    assert any(
        item.get("write_ptr_changed") == 1 and item.get("previous_empty") == 1
        for item in observations
    )
    assert not recorder.key_hit("two_fetch_waylookup_result", "single_fallback")


@pytest.mark.parametrize("exception0,exception1", [(0, 0), (0, 1), (1, 0), (0, None)])
def test_two_fetch_mainpipe_refill_completion_bin(tmp_path, exception0, exception1):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("main_s1_valid", 1)
    dut.set_key("main_req1_valid", 1)
    dut.set_key("main_s1_ftq0_flag", 0)
    dut.set_key("main_s1_ftq0_value", 3)
    dut.set_key("main_s1_ftq1_flag", 0)
    dut.set_key("main_s1_ftq1_value", 4)
    dut.set_key("main_s1_exception0", exception0)
    if exception1 is not None:
        dut.set_key("main_s1_exception1", exception1)
    expected_completion = exception0 == exception1 == 0
    dut.set_key("main_s1_mmio", 0)
    dut.set_key("main_s1_flush", 0)
    dut.set_key("backend_redirect", 0)
    dut.set_key("ifu_valid", 0)
    dut.set_key("ifu_ready", 0)
    dut.set_key("ifu_req1_valid", 0)
    for index, value in enumerate((0, 0, 1, 0)):
        dut.set(f"Frontend_top.Frontend.inner_icache.mainPipe.s1_shouldFetch_{index}", value)
        dut.set(f"Frontend_top.Frontend.inner_icache.mainPipe.s1_mshrValid_{index // 2}_{index % 2}", 0)
        dut.set(f"Frontend_top.Frontend.inner_icache.mainPipe.s1_mshrValidReg_{index // 2}_{index % 2}", 0)

    sample_two_fetch_coverage(recorder, env, 1)
    assert (recorder._two_fetch_refill_pending is not None) == expected_completion

    dut.set_key("main_s1_valid", 0)
    dut.set("Frontend_top.Frontend.inner_icache.mainPipe.s1_mshrValid_1_0", 1)
    sample_two_fetch_coverage(recorder, env, 2)

    dut.set("Frontend_top.Frontend.inner_icache.mainPipe.s1_mshrValid_1_0", 0)
    dut.set("Frontend_top.Frontend.inner_icache.mainPipe.s1_mshrValidReg_1_0", 1)
    dut.set_key("ifu_valid", 1)
    dut.set_key("ifu_ready", 1)
    dut.set_key("ifu_req1_valid", 1)
    dut.set_key("ifu_req0_ftq_flag", 0)
    dut.set_key("ifu_req0_ftq_value", 3)
    dut.set_key("ifu_req1_ftq_flag", 0)
    dut.set_key("ifu_req1_ftq_value", 4)
    sample_two_fetch_coverage(recorder, env, 3)

    assert recorder.key_hit("two_fetch_mainpipe_hit_pattern", "hit_miss") == expected_completion
    assert recorder.key_hit("two_fetch_mainpipe_completion", "wait_refill_then_dual") == expected_completion


def test_two_fetch_checker_second_invalid_taken_bin(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    recorder._two_fetch_last_dual_cycle = 6
    dut.set_key("checker_valid", 1)
    dut.set_key("checker_block_sel", 1)
    dut.set_key("checker_cross_block", 0)
    dut.set_key("checker_invalid", 1)
    dut.set_key("fixed_instr_valid", 1)

    sample_two_fetch_coverage(recorder, env, 7)

    assert recorder.key_hit("two_fetch_checker_redirect", "second_block")
    assert recorder.key_hit("two_fetch_checker_priority", "second_after_first_valid")
    assert recorder.key_hit("two_fetch_invalid_taken", "second_redirect")


def test_checker_priority_does_not_infer_two_faults_from_select_only(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    recorder._two_fetch_last_dual_cycle = 6
    dut.set_key("checker_valid", 1)
    dut.set_key("checker_block_sel", 0)
    dut.set_key("checker_cross_block", 0)

    sample_two_fetch_coverage(recorder, env, 7)

    assert recorder.key_hit("two_fetch_checker_redirect", "first_block")
    assert not recorder.key_hit("two_fetch_checker_priority", "first_masks_second")


def test_two_fetch_checker_cross_block_instr_selects_second_owner(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    recorder._two_fetch_last_dual_cycle = 6
    dut.set_key("checker_valid", 1)
    dut.set_key("checker_block_sel", 0)
    dut.set_key("checker_cross_block", 1)

    sample_two_fetch_coverage(recorder, env, 7)

    assert recorder.key_hit("two_fetch_checker_redirect", "second_block")


def test_compressed_cfvec_uses_expanded_instruction_for_cfi_classification(tmp_path):
    from env.funcov import _classify_cfi_kind

    assert _classify_cfi_kind(0x0000006F, True) == "jal"
    assert _classify_cfi_kind(0x00000063, True) == "branch"
    assert _classify_cfi_kind(0x00008067, True) == "jalr"


def test_two_fetch_backend_two_ftq_source_and_mixed_bins(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    recorder._two_fetch_last_dual_cycle = 8
    for slot in range(8):
        dut.set(f"io_backend_cfVec_{slot}_valid", 0)

    entries = (
        (0, 0x8000001E, 1, 0x00000001, 0, 3),
        (1, 0x80000020, 0, 0x00000013, 0, 4),
    )
    for slot, pc, is_rvc, instr, flag, value in entries:
        base = f"io_backend_cfVec_{slot}_"
        dut.set(base + "valid", 1)
        dut.set(base + "bits_foldpc", fold_pc(pc))
        dut.cfvec_pcs[int(slot)] = int(pc)
        dut.set(base + "bits_isRvc", is_rvc)
        dut.set(base + "bits_instr", instr)
        dut.set(base + "bits_predTaken", 0)
        dut.set(base + "bits_ftqPtr_flag", flag)
        dut.set(base + "bits_ftqPtr_value", value)
        for cause in (1, 2, 12, 19, 20):
            dut.set(base + f"bits_exceptionVec_{cause}", 0)

    sample_cfvec_coverage(recorder, env, 9)

    assert recorder.key_hit("two_fetch_ifu_source", "two_ftq_sources")
    assert recorder.key_hit("two_fetch_delivery", "two_ftq_entries_same_cycle")
    assert recorder.key_hit("two_fetch_cross_block", "mixed_rvc_rvi")
    assert recorder.key_hit("two_fetch_cross_block", "rvc_independent")


def test_canonical_registry_matches_the_single_sampler_contract():
    repo_root = _repo_root()
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        active = {
            (row["Coverage_Group"].strip(), row["Bin_Name"].strip())
            for row in csv.DictReader(handle)
            if row["Coverpoint"].strip()
        }
    assert active == set(FUNCTIONAL_COVERAGE_SAMPLER_BIN_KEYS)
    assert len(CFVEC_SAMPLER_BIN_KEYS) == 17
    assert len(IFU_CFVEC_SAMPLER_BIN_KEYS) == 94
    assert len(TWO_FETCH_SAMPLER_BIN_KEYS) == 41
    assert len(ICACHE_MAINPIPE_SAMPLER_BIN_KEYS) == 54
    assert len(ICACHE_PREFETCHPIPE_SAMPLER_BIN_KEYS) == 37
    assert len(ICACHE_MISSUNIT_SAMPLER_BIN_KEYS) == 40
    assert len(ICACHE_WAYLOOKUP_SAMPLER_BIN_KEYS) == 41
    assert len(ICACHE_HITMISS_SAMPLER_BIN_KEYS) == 10


def test_cfvec_mixed_bins_are_window_scoped_and_do_not_hit_on_rvi_only(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path / "homogeneous")

    _set_cfvec_entries(dut, [(0, 0x80000000, 0, 0x00000013)])
    sample_cfvec_coverage(recorder, env, 1)
    _set_cfvec_entries(dut, [(0, 0x80000004, 0, 0x00000013)])
    sample_cfvec_coverage(recorder, env, 2)

    assert not recorder.key_hit("ifu_instr_size_type", "mixed_rvi_rvc_seen")
    assert not recorder.key_hit("ifu_pc_step_type", "mixed_no_gap_no_dup")

    mixed, mixed_env, mixed_dut = _make_recorder(tmp_path / "mixed")
    _set_cfvec_entries(
        mixed_dut,
        [
            (0, 0x80000000, 0, 0x00000013),
            (1, 0x80000004, 1, 0x00000001),
        ],
    )
    sample_cfvec_coverage(mixed, mixed_env, 3)

    assert mixed.key_hit("ifu_instr_size_type", "mixed_rvi_rvc_seen")
    assert mixed.key_hit("ifu_pc_step_type", "mixed_no_gap_no_dup")


def test_cfvec_redirect_invalidates_current_and_next_cycle(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    recorder.handle_event({"type": "backend.redirect", "cycle": 10, "payload": {}})
    _set_cfvec_entries(dut, [(0, 0x80000000, 0, 0x00000013)])
    sample_cfvec_coverage(recorder, env, 10)
    sample_cfvec_coverage(recorder, env, 11)
    sample_cfvec_coverage(recorder, env, 12)
    assert not recorder.key_hit("ifu_instr_size_type", "rvi_seen")

    sample_cfvec_coverage(recorder, env, 13)
    assert recorder.key_hit("ifu_instr_size_type", "rvi_seen")


def test_native_cfvec_model_gates_sampling_during_reset_and_resumes_after_release(tmp_path):
    recorder, env, dut = _make_recorder(tmp_path)
    model = IfuCfvecToffeeCoverage(recorder, sink=recorder.toffee_sink)
    _set_cfvec_entries(dut, [(0, 0x80000000, 0, 0x00000013)])
    dut.set("reset", 1)
    recorder._ifu_last_cfvec = {"pc": 0xDEADBEEF, "is_rvc": 0, "slot": 0}

    recorder.begin_cycle_snapshot(1)
    model.on_cycle(1)

    assert model._ifu_last_cfvec is None
    assert not recorder.key_hit("ifu_instr_size_type", "rvi_seen")

    dut.set("reset", 0)
    recorder.begin_cycle_snapshot(2)
    model.on_cycle(2)

    assert recorder.key_hit("ifu_instr_size_type", "rvi_seen")


def test_sampler_cannot_silently_mark_an_unmodeled_bin(tmp_path):
    recorder, _env, _dut = _make_recorder(tmp_path)
    with pytest.raises(KeyError, match="unmodeled bin"):
        recorder.mark("old_bpu_group", "old_ftq_bin", 1)


def test_two_fetch_signal_map_matches_current_frontend_offset():
    offset = frontend_offset_path()
    if not offset.exists():
        return

    from env.funcov.registry import decode_signal_inventory_name

    registered = {
        decode_signal_inventory_name(line[len("  - name: "):])
        for line in offset.read_text(encoding="utf-8").splitlines()
        if line.startswith("  - name: ")
    }
    dynamic_ftq_start_keys = {"ftq_req0_start", "ftq_req1_start"}
    missing = [
        key
        for key, candidates in _TWO_FETCH_SIGNALS.items()
        if key not in dynamic_ftq_start_keys
        and not any(signal in registered for signal in candidates)
    ]
    assert not missing
    # Both per-request native exception buses are needed for dual-fetch
    # admission. Neither an old scalar nor request0 alone can stand for them.
    assert {
        f"Frontend_top.Frontend.inner_icache.mainPipe.s1_exception_{index}_value"
        for index in (0, 1)
    } <= registered
    assert {
        "Frontend_top.Frontend.inner_ftq.entryQueue_0_startPc_addr",
        "Frontend_top.Frontend.inner_ftq.entryQueue_63_startPc_addr",
    } <= registered

    generated = [
        *(
            f"Frontend_top.Frontend.inner_icache.mainPipe.s1_shouldFetch_{index}"
            for index in range(4)
        ),
        *(
            "Frontend_top.Frontend.inner_icache.wayLookup.entryUpdate_updated"
            + ("" if index == 0 else f"_{index}")
            for index in range(64)
        ),
        *(
            f"Frontend_top.Frontend.inner_icache.wayLookup.entries_{index}_isMmio"
            for index in range(32)
        ),
        *(
            f"Frontend_top.Frontend.inner_ifu.instrBoundary.io_resp_rawInstrVec_{index}_{field}"
            for field in ("blockSel", "isCrossBlockInstr")
            for index in range(31)
        ),
    ]
    generated.extend(
        f"Frontend_top.Frontend.inner_ifu.predChecker.remaskFault_{index}"
        for index in range(34)
    )
    generated.append("Frontend_top.Frontend.inner_ifu.s2_fixedInstrValid")
    assert not [signal for signal in generated if signal not in registered]


def test_split_sampler_provenance_uses_the_runtime_file_set():
    split_modules = {
        "funcov/py/ftq/two_fetch_funcov.py",
        "funcov/py/ftq/ftq_request_funcov.py",
        "funcov/py/ftq/waylookup_funcov.py",
        "funcov/py/ftq/mainpipe_funcov.py",
        "funcov/py/ftq/ifu_delivery_funcov.py",
        "funcov/py/ftq/checker_funcov.py",
        "funcov/py/ifu/cfvec_funcov.py",
        "funcov/py/ifu/compact_funcov.py",
    }

    assert split_modules <= set(funcov_sampler_paths())
    assert all(path.is_file() for path in funcov_sampler_paths().values())
    assert _current_sampler_sha256() == current_funcov_sampler_sha256()


def test_ftq_split_modules_partition_the_compatibility_sampler_contract():
    module_groups = (
        REQUEST_COVERAGE_GROUPS,
        WAYLOOKUP_COVERAGE_GROUPS,
        MAINPIPE_COVERAGE_GROUPS,
        IFU_DELIVERY_COVERAGE_GROUPS,
        CHECKER_COVERAGE_GROUPS,
    )
    module_keys = (
        REQUEST_SAMPLER_BIN_KEYS,
        WAYLOOKUP_SAMPLER_BIN_KEYS,
        MAINPIPE_SAMPLER_BIN_KEYS,
        IFU_DELIVERY_SAMPLER_BIN_KEYS,
        CHECKER_SAMPLER_BIN_KEYS,
    )

    groups: set[str] = set()
    keys: set[tuple[str, str]] = set()
    for coverage_groups, sampler_keys in zip(module_groups, module_keys):
        assert groups.isdisjoint(coverage_groups)
        assert keys.isdisjoint(sampler_keys)
        groups.update(coverage_groups)
        keys.update(sampler_keys)

    assert groups == set(TWO_FETCH_COVERPOINTS)
    assert keys == set(TWO_FETCH_SAMPLER_BIN_KEYS)


def test_two_fetch_backannotation_matches_registry_and_sampler():
    repo_root = _repo_root()
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    with pilot_path.open(encoding="utf-8-sig", newline="") as f:
        pilot_rows = [row for row in csv.DictReader(f) if row["Coverage_Group"] in TWO_FETCH_COVERPOINTS]
    assert len(pilot_rows) == 41
    assert all(row["Coverpoint"] for row in pilot_rows)
    assert all(
        row["Coverpoint"] == TWO_FETCH_COVERPOINTS[row["Coverage_Group"]]
        for row in pilot_rows
    )
    assert {
        (row["Coverage_Group"], row["Coverpoint"], row["Bin_Name"])
        for row in pilot_rows
    } == {
        (group, TWO_FETCH_COVERPOINTS[group], bin_name)
        for group, bin_name in TWO_FETCH_SAMPLER_BIN_KEYS
    }
    assert {
        (row["Coverage_Group"], row["Bin_Name"])
        for row in pilot_rows
    } == TWO_FETCH_SAMPLER_BIN_KEYS

    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )
    from tests.py.jiabowen.sv_mapping import check_sv_mapping

    expected = {row["TP_ID"] for row in pilot_rows}
    assert len(expected) == 41
    mapped = []
    with testpoint_path.open(encoding="utf-8-sig", newline="") as stream:
        for row in csv.DictReader(stream):
            if row["TP_ID"] in expected:
                check_sv_mapping(row["coverage"])
                mapped.append(row["TP_ID"])
    assert sorted(mapped) == sorted(expected)


def test_frontend_fixture_has_one_funcov_path_and_keeps_code_coverage(tmp_path):
    repo_root = _repo_root()
    frontend_root = repo_root / "src/test/python/Frontend"
    fixture_source = (frontend_root / "env/runtime/fixtures.py").read_text(encoding="utf-8")
    sampler_source = (frontend_root / "env/funcov/__init__.py").read_text(encoding="utf-8")
    recorder_source = (frontend_root / "env/funcov/recorder.py").read_text(encoding="utf-8")
    hub = FrontendFuncovSampleHub.from_pilot_csv(
        default_pilot_csv_path(),
        testcase_name="contract",
        artifact_tag="contract",
        output_dir=tmp_path,
    )

    assert not (frontend_root / "env/coverage_def.py").exists()
    assert "FrontendFuncovSampleHub.from_pilot_csv" in fixture_source
    assert "ToffeeCoverageSink.from_registry" in fixture_source
    assert "FunctionalCoverageRecorder" not in fixture_source
    assert "TB_ENABLE_TOFFEE_FUNCOV" not in fixture_source
    assert "get_coverage_groups" not in fixture_source
    assert "bpu_basic_pred_type" not in sampler_source
    assert "bpu_basic_pred_type" not in recorder_source
    assert "s1_icacheMeta_0_itlbPbmt" not in recorder_source
    assert "s1_icacheMeta_0_pmpMmio" not in recorder_source
    assert "s1_icacheMetaIn_0_itlbPbmt" in recorder_source
    assert "s1_icacheMetaIn_0_pmpMmio" in recorder_source
    with default_pilot_csv_path().open(encoding="utf-8-sig", newline="") as handle:
        active_registry = [
            (toffee_bin_id(row), row["Coverage_Group"].strip(),
             row["Coverpoint"].strip(), row["Bin_Name"].strip())
            for row in csv.DictReader(handle) if row["Coverpoint"].strip()
        ]
    assert sorted((item.bin_id, item.coverage_group, item.coverpoint, item.bin_name)
                  for item in hub.definitions) == sorted(active_registry)
    assert all(item.coverpoint for item in hub.definitions)
    assert "set_line_coverage" in fixture_source
    assert "TB_ENABLE_TOFFEE_LINE_COVERAGE" in fixture_source
    assert not (frontend_root / "docs/frontend_bt_functional_coverage_pilot.csv").exists()


def test_frontend_runners_keep_artifacts_scoped_to_one_run():
    frontend_root = _frontend_root()
    pipeline_source = (frontend_root / "scripts/run_bin_trace_pipeline.sh").read_text(
        encoding="utf-8"
    )
    wrapper_source = (frontend_root / "scripts/run_baremode_asm_bin_trace.sh").read_text(
        encoding="utf-8"
    )
    asm_source = (frontend_root / "scripts/asm_to_jsonl.sh").read_text(encoding="utf-8")
    raw_coverage_source = (frontend_root / "scripts/report_raw_code_coverage.py").read_text(
        encoding="utf-8"
    )
    html_coverage_source = (frontend_root / "scripts/gen_coverage_html.sh").read_text(
        encoding="utf-8"
    )

    assert 'FRONTEND_ARTIFACTS_ROOT="$(frontend_artifacts_root_path "${REPO_DIR}")"' in pipeline_source
    assert 'ARTIFACT_ROOT="${TB_ARTIFACT_DIR:-${FRONTEND_ARTIFACTS_ROOT}/${RUN_ID}}"' in pipeline_source
    assert "TB_RUN_ID must contain only" in pipeline_source
    assert 'FRONTEND_ARTIFACTS_ROOT="$(frontend_artifacts_root_path "${REPO_DIR}")"' in wrapper_source
    assert 'TB_ARTIFACT_DIR="${TB_ARTIFACT_DIR:-${FRONTEND_ARTIFACTS_ROOT}/${TB_RUN_ID}}"' in wrapper_source
    assert 'TB_RUN_COMMAND="${TB_RUN_COMMAND% }"' in wrapper_source
    assert (
        'TB_FUNCOV_TARGET_TESTCASES="${TB_FUNCOV_TARGET_TESTCASES:-}"'
        in wrapper_source
    )
    assert '${ARTIFACT_ROOT}/inputs/${BIN_STEM}.trace.jsonl' in pipeline_source
    assert '${ARTIFACT_ROOT}/inputs/${BIN_STEM}.nemu.log' in pipeline_source
    assert 'PIPELINE_REASON="artifact_output_not_empty"' in pipeline_source
    assert 'NEMU_LOG_PATH="${NEMU_LOG_PATH}"' in wrapper_source
    assert "refusing to overwrite non-empty run root" in wrapper_source
    assert "refusing to overwrite non-empty run root" in asm_source
    assert "fe_baremode_python_pilot_mix" not in wrapper_source
    assert not (frontend_root / "tests/asm_cases/fe_baremode_python_pilot_mix.S").exists()
    for source in (pipeline_source, wrapper_source, asm_source):
        assert "/NEMU/logs/" not in source
    assert 'required=True' in raw_coverage_source
    assert '"--json-output"' in raw_coverage_source
    assert 'coverage input is required' in html_coverage_source
    assert 'DEFAULT_DATA_DIR' not in html_coverage_source


def test_raw_code_coverage_report_writes_run_scoped_json(tmp_path):
    run_root = tmp_path / "run"
    data_dir = run_root / "coverage"
    funcov_dir = run_root / "funcov"
    source_root = tmp_path / "build-frontend"
    output_path = tmp_path / "report" / "code_coverage_summary.json"
    frontend_root = _frontend_root()
    data_dir.mkdir(parents=True)
    funcov_dir.mkdir(parents=True)
    pylib = source_root / "pylib-verilator" / "Frontend"
    rtl = source_root / "rtl"
    pylib.mkdir(parents=True)
    rtl.mkdir(parents=True)
    (pylib / "libUTFrontend.so").write_bytes(b"dut-model")
    (pylib / "_UT_Frontend.so").write_bytes(b"python-extension")
    (pylib / "Frontend_offset.yaml").write_text("signals: []\n", encoding="utf-8")
    (rtl / "Frontend.sv").write_text("module Frontend;\nendmodule\n", encoding="utf-8")
    write_frontend_build_manifest(
        source_root / "frontend_build_manifest.verilator.json",
        build_root=source_root,
        dut_source_sha="a" * 40,
        source_tree_dirty=False,
        build_config="frontend-test",
        build_command="make frontend",
        simulator="verilator",
    )
    manifest = load_frontend_build_manifest(source_root, simulator="verilator")
    manifest_path = source_root / "frontend_build_manifest.verilator.json"
    sampler_sha256 = current_funcov_sampler_sha256()
    verification_env_sha256 = current_verification_environment_sha256()
    (run_root / "waveforms").mkdir(parents=True, exist_ok=True)
    waveform_path = run_root / "waveforms" / "case.fst"
    waveform_path.write_bytes(b"fst")
    (data_dir / "case.dat").write_text(
        "C \x01f\x02Frontend.sv\x01t\x02line\x01x\x021\x02 1\n"
        "C \x01f\x02Frontend.sv\x01t\x02branch\x01x\x022\x02 0\n",
        encoding="utf-8",
    )
    (data_dir / "case_2.dat").write_text(
        "C \x01f\x02Frontend.sv\x01t\x02line\x01x\x021\x02 1\n"
        "C \x01f\x02Frontend.sv\x01t\x02branch\x01x\x022\x02 0\n",
        encoding="utf-8",
    )
    provenance = {
        "dut_source_sha": "a" * 40,
        "dut_build_sha256": manifest["dut_build_sha256"],
        "dut_python_extension_sha256": manifest["dut_python_extension_sha256"],
        "generated_rtl_sha256": manifest["generated_rtl_sha256"],
        "registry_sha256": hashlib.sha256(
            default_pilot_csv_path().read_bytes()
        ).hexdigest(),
        "definitions_sha256": hashlib.sha256(b"[]").hexdigest(),
        "sampler_sha256": sampler_sha256,
        "sampler_domains": ["all"],
        "verification_env_sha256": verification_env_sha256,
        "signal_contract_sha256": manifest["signal_contract_sha256"],
        "build_manifest_sha256": hashlib.sha256(manifest_path.read_bytes()).hexdigest(),
        "simulator": "verilator",
        "implementation_sha": "a" * 40,
        "design_baseline_sha": "a" * 40,
        "source_sha_override": False,
        "source_delta_sha256": hashlib.sha256(b"").hexdigest(),
        "source_delta_files": [],
        "source_delta_policy": "none",
        "compatibility_signature": hashlib.sha256(
            json.dumps(
                {
                    "simulator": "verilator",
                    "dut_source_sha": "a" * 40,
                    "implementation_sha": "a" * 40,
                    "design_baseline_sha": "a" * 40,
                    "source_sha_override": False,
                    "source_delta_sha256": hashlib.sha256(b"").hexdigest(),
                    "source_delta_files": [],
                    "source_delta_policy": "none",
                    "dut_build_sha256": manifest["dut_build_sha256"],
                    "dut_python_extension_sha256": manifest["dut_python_extension_sha256"],
                    "generated_rtl_sha256": manifest["generated_rtl_sha256"],
                    "registry_sha256": hashlib.sha256(
                        default_pilot_csv_path().read_bytes()
                    ).hexdigest(),
                    "sampler_sha256": sampler_sha256,
                    "sampler_domains": ["all"],
                    "verification_env_sha256": verification_env_sha256,
                    "signal_contract_sha256": manifest["signal_contract_sha256"],
                    "build_config": "frontend-test",
                    "toolchain": "python-test",
                },
                sort_keys=True,
                separators=(",", ":"),
            ).encode("utf-8")
        ).hexdigest(),
        "build_manifest_status": "valid",
        "build_manifest_reasons": [],
        "build_config": "frontend-test",
        "toolchain": "python-test",
    }
    (funcov_dir / "case.funcov.json").write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "unit_codecov",
                "source_csv": str(default_pilot_csv_path()),
                "definitions": [],
                "waveform_path": str(waveform_path),
                "line_coverage_path": str(data_dir / "case.dat"),
                "provenance": provenance,
                "run": _eligible_run("unit-codecov-json", outcome="passed", exit_code=0),
                "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
                "errors": [],
                "hits": {},
            }
        ),
        encoding="utf-8",
    )
    waveform_path_2 = run_root / "waveforms" / "case_2.fst"
    waveform_path_2.write_bytes(b"fst")
    run_2 = _eligible_run("unit-codecov-json", outcome="passed", exit_code=0)
    run_2["testcase_nodeid"] = "tests/test_case.py::test_case_2"
    (funcov_dir / "case_2.funcov.json").write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "unit_codecov_2",
                "source_csv": str(default_pilot_csv_path()),
                "definitions": [],
                "waveform_path": str(waveform_path_2),
                "line_coverage_path": str(data_dir / "case_2.dat"),
                "provenance": provenance,
                "run": run_2,
                "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
                "errors": [],
                "hits": {},
            }
        ),
        encoding="utf-8",
    )
    result = subprocess.run(
        [
            sys.executable,
            str(frontend_root / "scripts/report_raw_code_coverage.py"),
            "--data-dir",
            str(data_dir),
            "--source-root",
            str(source_root),
            "--run-id",
            "unit-codecov-json",
            "--json-output",
            str(output_path),
        ],
        check=False,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )

    assert result.returncode == 0, result.stderr
    summary = json.loads(output_path.read_text(encoding="utf-8"))
    assert summary["run_id"] == "unit-codecov-json"
    assert summary["dat_files"] == [
        {"path": str((data_dir / "case.dat").resolve()), "size_bytes": 64},
        {"path": str((data_dir / "case_2.dat").resolve()), "size_bytes": 64},
    ]
    assert summary["provenance"]["run_ids"] == []
    assert summary["provenance"]["provenance_skipped"] is True
    assert all("testcase_nodeid" not in item for item in summary["provenance"]["dat_files"])
    assert summary["overall"]["line"] == {"hit": 1, "total": 1, "pct": 100.0}
    assert summary["overall"]["branch"] == {"hit": 0, "total": 1, "pct": 0.0}
    assert summary["scopes"]["all"]["source_lines"] == 2


def _raw_coverage_harness(tmp_path):
    run_root = tmp_path / "run"
    data_dir = run_root / "coverage"
    funcov_dir = run_root / "funcov"
    source_root = tmp_path / "build-frontend"
    output_path = tmp_path / "report" / "code_coverage_summary.json"
    frontend_root = _frontend_root()
    data_dir.mkdir(parents=True)
    funcov_dir.mkdir(parents=True)
    pylib = source_root / "pylib-verilator" / "Frontend"
    rtl = source_root / "rtl"
    pylib.mkdir(parents=True)
    rtl.mkdir(parents=True)
    (pylib / "libUTFrontend.so").write_bytes(b"dut-model")
    (pylib / "_UT_Frontend.so").write_bytes(b"python-extension")
    (pylib / "Frontend_offset.yaml").write_text("signals: []\n", encoding="utf-8")
    (rtl / "Frontend.sv").write_text("module Frontend;\nendmodule\n", encoding="utf-8")
    write_frontend_build_manifest(
        source_root / "frontend_build_manifest.verilator.json",
        build_root=source_root,
        dut_source_sha="a" * 40,
        source_tree_dirty=False,
        build_config="frontend-test",
        build_command="make frontend",
        simulator="verilator",
    )
    manifest = load_frontend_build_manifest(source_root, simulator="verilator")
    manifest_path = source_root / "frontend_build_manifest.verilator.json"
    sampler_sha256 = current_funcov_sampler_sha256()
    verification_env_sha256 = current_verification_environment_sha256()
    (run_root / "waveforms").mkdir(parents=True, exist_ok=True)
    waveform_path = run_root / "waveforms" / "case.fst"
    waveform_path.write_bytes(b"fst")
    dat_path = data_dir / "case.dat"
    dat_path.write_text(
        "C \x01f\x02Frontend.sv\x01t\x02line\x01x\x021\x02 1\n"
        "C \x01f\x02Frontend.sv\x01t\x02branch\x01x\x022\x02 0\n",
        encoding="utf-8",
    )
    provenance = {
        "dut_source_sha": "a" * 40,
        "dut_build_sha256": manifest["dut_build_sha256"],
        "dut_python_extension_sha256": manifest["dut_python_extension_sha256"],
        "generated_rtl_sha256": manifest["generated_rtl_sha256"],
        "registry_sha256": hashlib.sha256(default_pilot_csv_path().read_bytes()).hexdigest(),
        "definitions_sha256": hashlib.sha256(b"[]").hexdigest(),
        "sampler_sha256": sampler_sha256,
        "sampler_domains": ["all"],
        "verification_env_sha256": verification_env_sha256,
        "signal_contract_sha256": manifest["signal_contract_sha256"],
        "build_manifest_sha256": hashlib.sha256(manifest_path.read_bytes()).hexdigest(),
        "simulator": "verilator",
        "implementation_sha": "a" * 40,
        "design_baseline_sha": "a" * 40,
        "source_sha_override": False,
        "source_delta_sha256": hashlib.sha256(b"").hexdigest(),
        "source_delta_files": [],
        "source_delta_policy": "none",
        "compatibility_signature": hashlib.sha256(
            json.dumps(
                {
                    "simulator": "verilator",
                    "dut_source_sha": "a" * 40,
                    "implementation_sha": "a" * 40,
                    "design_baseline_sha": "a" * 40,
                    "source_sha_override": False,
                    "source_delta_sha256": hashlib.sha256(b"").hexdigest(),
                    "source_delta_files": [],
                    "source_delta_policy": "none",
                    "dut_build_sha256": manifest["dut_build_sha256"],
                    "dut_python_extension_sha256": manifest["dut_python_extension_sha256"],
                    "generated_rtl_sha256": manifest["generated_rtl_sha256"],
                    "registry_sha256": hashlib.sha256(
                        default_pilot_csv_path().read_bytes()
                    ).hexdigest(),
                    "sampler_sha256": sampler_sha256,
                    "sampler_domains": ["all"],
                    "verification_env_sha256": verification_env_sha256,
                    "signal_contract_sha256": manifest["signal_contract_sha256"],
                    "build_config": "frontend-test",
                    "toolchain": "python-test",
                },
                sort_keys=True,
                separators=(",", ":"),
            ).encode("utf-8")
        ).hexdigest(),
        "build_manifest_status": "valid",
        "build_manifest_reasons": [],
        "build_config": "frontend-test",
        "toolchain": "python-test",
    }
    return {
        "run_root": run_root,
        "data_dir": data_dir,
        "funcov_dir": funcov_dir,
        "source_root": source_root,
        "output_path": output_path,
        "frontend_root": frontend_root,
        "waveform_path": waveform_path,
        "dat_path": dat_path,
        "provenance": provenance,
    }


def _run_raw_code_coverage_report(harness):
    return subprocess.run(
        [
            sys.executable,
            str(harness["frontend_root"] / "scripts/report_raw_code_coverage.py"),
            "--data-dir",
            str(harness["data_dir"]),
            "--source-root",
            str(harness["source_root"]),
            "--run-id",
            "unit-codecov-toffee",
            "--json-output",
            str(harness["output_path"]),
        ],
        check=False,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )


def _write_toffee_sidecar(harness, *, incomplete=None):
    incomplete = set(incomplete or ())
    run_meta = {
        "run_id": "unit-codecov-toffee",
        "outcome": "passed",
        "exit_code": 0,
        "checker": {"status": "pass", "error_count": 0, "errors": []},
        "testcase_nodeid": "tests/test_case.py::test_case",
    }
    execution = {
        "testcase_nodeid": "tests/test_case.py::test_case",
        "line_coverage_path": str(harness["dat_path"]),
        "waveform_path": str(harness["waveform_path"]),
    }
    stats = {"monitor": {"cycles_total": 1, "error_count": 0, "errors": []}}
    if "testcase_nodeid" in incomplete:
        run_meta.pop("testcase_nodeid", None)
        execution.pop("testcase_nodeid", None)
    if "waveform_path" in incomplete:
        execution.pop("waveform_path", None)
    if "monitor" in incomplete:
        stats = {}
    payload = {
        "schema_version": 1,
        "collector": {"toffee-test": "test", "pytoffee": "test"},
        "metadata": {
            "mode": "formal",
            "run": run_meta,
            "execution": execution,
            "stats": stats,
            "errors": [],
            "provenance": harness["provenance"],
        },
        "summary": {},
        "bin_ids": {},
        "coverage": {"groups": []},
    }
    path = harness["funcov_dir"] / "case.toffee.funcov.json"
    path.write_text(json.dumps(payload), encoding="utf-8")
    return path


def test_raw_code_coverage_report_accepts_toffee_formal_sidecar(tmp_path):
    harness = _raw_coverage_harness(tmp_path)
    sidecar = _write_toffee_sidecar(harness)
    result = _run_raw_code_coverage_report(harness)
    assert result.returncode == 0, result.stderr
    summary = json.loads(harness["output_path"].read_text(encoding="utf-8"))
    assert summary["provenance"]["dat_files"][0]["funcov_path"] == str(sidecar.resolve())
    assert summary["overall"]["line"] == {"hit": 1, "total": 1, "pct": 100.0}


def test_raw_code_coverage_report_rejects_incomplete_toffee_sidecar(tmp_path):
    harness = _raw_coverage_harness(tmp_path)
    _write_toffee_sidecar(harness, incomplete={"testcase_nodeid", "waveform_path", "monitor"})
    result = _run_raw_code_coverage_report(harness)
    assert result.returncode == 2
    assert (
        "sidecar lacks testcase_nodeid" in result.stderr
        or "funcov sidecar" in result.stderr
        or "toffee sidecar" in result.stderr
    )


def test_raw_code_coverage_report_prefers_toffee_over_audit_legacy(tmp_path):
    harness = _raw_coverage_harness(tmp_path)
    toffee_path = _write_toffee_sidecar(harness)
    audit_dir = harness["run_root"] / "audit" / "legacy-funcov"
    audit_dir.mkdir(parents=True, exist_ok=True)
    (audit_dir / "case.funcov.json").write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "unit_codecov_audit",
                "source_csv": str(default_pilot_csv_path()),
                "definitions": [],
                "waveform_path": str(harness["waveform_path"]),
                "line_coverage_path": str(harness["dat_path"]),
                "provenance": harness["provenance"],
                "run": _eligible_run("unit-codecov-toffee", outcome="passed", exit_code=0),
                "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
                "errors": [],
                "hits": {},
            }
        ),
        encoding="utf-8",
    )
    result = _run_raw_code_coverage_report(harness)
    assert result.returncode == 0, result.stderr
    summary = json.loads(harness["output_path"].read_text(encoding="utf-8"))
    assert summary["provenance"]["dat_files"][0]["funcov_path"] == str(toffee_path.resolve())


def test_effective_run_id_honors_explicit_value_after_default_generation(monkeypatch):
    import env.runtime.fixtures as fixtures_module

    previous_default = fixtures_module._DEFAULT_RUN_ID
    try:
        fixtures_module._DEFAULT_RUN_ID = None
        monkeypatch.delenv("TB_RUN_ID", raising=False)
        generated = fixtures_module._effective_run_id()
        assert generated.startswith("frontend_pytest_")

        monkeypatch.setenv("TB_RUN_ID", "late-explicit-run")
        assert fixtures_module._effective_run_id() == "late-explicit-run"
    finally:
        fixtures_module._DEFAULT_RUN_ID = previous_default


def test_funcov_artifact_records_explicit_targets(tmp_path):
    recorder, _env, _dut = _make_recorder(
        tmp_path,
        target_bin_ids=["BIN-501"],
        target_tp_ids=["TP-001"],
    )

    assert recorder.coverage_targets == {
        "bin_ids": ["BIN-501"],
        "hit_keys": ["two_fetch_ftq_eligibility::request_eligibility::eligible_dual"],
        "tp_ids": ["TP-001"],
        "testcases": [],
    }

    with pytest.raises(ValueError, match="unknown functional coverage target Bin_ID"):
        _make_recorder(tmp_path / "bad_target", target_bin_ids=["BIN-9999"])


def test_funcov_targets_resolve_from_exact_registry_testcase(tmp_path):
    recorder, _env, _dut = _make_recorder(
        tmp_path,
        target_testcases=["fe_2fetch_trained_short_blocks", "unrelated_case"],
    )

    assert recorder.coverage_targets["testcases"] == [
        "fe_2fetch_trained_short_blocks",
        "unrelated_case",
    ]
    assert recorder.coverage_targets["bin_ids"] == [
        "BIN-501",
        "BIN-506",
        "BIN-508",
        "BIN-514",
        "BIN-520",
        "BIN-525",
        "BIN-526",
        "BIN-527",
        "BIN-528",
        "BIN-530",
        "BIN-537",
        "BIN-538",
        "BIN-539",
        "BIN-801",
        "BIN-802",
        "BIN-803",
        "BIN-804",
        "BIN-805",
        "BIN-806",
        "BIN-807",
        "BIN-808",
        "BIN-809",
        "BIN-810",
        "BIN-811",
        "BIN-813",
        "BIN-816",
        "BIN-828",
        "BIN-832",
        "BIN-833",
        "BIN-834",
        "BIN-835",
        "BIN-836",
        "BIN-837",
        "BIN-838",
        "BIN-839",
        "BIN-840",
        "BIN-841",
        "BIN-842",
        "BIN-845",
        "BIN-846",
        "BIN-847",
        "BIN-848",
        "BIN-849",
        "BIN-850",
        "BIN-851",
        "BIN-852",
        "BIN-853",
        "BIN-854",
        "BIN-855",
        "BIN-856",
        "BIN-857",
        "BIN-869",
        "BIN-870",
        "BIN-871",
        "BIN-873",
        "BIN-874",
        "BIN-875",
        "BIN-876",
        "BIN-883",
        "BIN-884",
        "BIN-885",
        "BIN-886",
        "BIN-887",
        "BIN-888",
    ]


def test_ifu_predecode_target_resolves_v3_predchecker_bins(tmp_path):
    recorder, _env, _dut = _make_recorder(
        tmp_path,
        target_testcases=["fe_ifu_predecode_full"],
    )

    assert {
        "BIN-889",
        "BIN-890",
        "BIN-891",
        "BIN-894",
        "BIN-895",
        "BIN-896",
        "BIN-897",
        "BIN-898",
    } <= set(recorder.coverage_targets["bin_ids"])


def test_cross_block_rvi_target_resolves_boundary_bins(tmp_path):
    recorder, _env, _dut = _make_recorder(
        tmp_path,
        target_testcases=["fe_2fetch_rvi_cross_block"],
    )

    assert recorder.coverage_targets["bin_ids"] == [
        "BIN-529",
        "BIN-858",
        "BIN-859",
        "BIN-860",
        "BIN-861",
        "BIN-862",
        "BIN-863",
        "BIN-864",
        "BIN-865",
        "BIN-866",
        "BIN-867",
        "BIN-868",
        "BIN-872",
    ]


def test_unmapped_bin_path_does_not_claim_registry_targets(tmp_path, monkeypatch):
    monkeypatch.setenv("TB_BIN_PATH", "/tmp/unknown_frontend_case.bin")

    recorder, _env, _dut = _make_recorder(
        tmp_path, target_testcases=["test_bin_trace"]
    )

    assert recorder.coverage_targets["testcases"] == ["test_bin_trace"]
    assert recorder.coverage_targets["bin_ids"] == []


def test_fixture_does_not_infer_funcov_testcase_from_bin_path(monkeypatch):
    monkeypatch.setenv("TB_BIN_PATH", "/tmp/cfi_mix_case.bin")
    monkeypatch.delenv("TB_FUNCOV_TARGET_TESTCASES", raising=False)
    node = SimpleNamespace(
        originalname="test_bin_trace",
        name="test_bin_trace",
        iter_markers=lambda _name: (),
    )

    targets = fixtures_module._funcov_targets(SimpleNamespace(node=node))

    assert targets == {
        "bin_ids": [],
        "tp_ids": [],
        "testcases": ["test_bin_trace"],
    }


def test_explicit_known_testcase_resolves_registry_targets(tmp_path, monkeypatch):
    monkeypatch.setenv(
        "TB_FUNCOV_TARGET_TESTCASES", "fe_2fetch_trained_short_blocks"
    )

    recorder, _env, _dut = _make_recorder(
        tmp_path, target_testcases=["fe_2fetch_trained_short_blocks"]
    )

    assert recorder.coverage_targets["bin_ids"]


def test_explicit_unknown_testcase_fails_target_resolution(tmp_path, monkeypatch):
    monkeypatch.setenv("TB_FUNCOV_TARGET_TESTCASES", "unknown_frontend_case")
    with pytest.raises(ValueError, match="does not resolve to an active registry bin"):
        _make_recorder(tmp_path, target_testcases=["unknown_frontend_case"])


def test_explicit_unknown_testcase_cannot_hide_behind_a_known_target(tmp_path, monkeypatch):
    monkeypatch.setenv("TB_FUNCOV_TARGET_TESTCASES", "unknown_frontend_case")
    with pytest.raises(ValueError, match="explicit testcase does not resolve"):
        _make_recorder(
            tmp_path,
            target_bin_ids=["BIN-501"],
            target_testcases=["fe_2fetch_trained_short_blocks"],
        )


def test_build_manifest_binds_source_sha_to_compiled_artifacts(tmp_path):
    build_root = tmp_path / "build-frontend"
    pylib = build_root / "pylib-verilator" / "Frontend"
    rtl = build_root / "rtl"
    pylib.mkdir(parents=True)
    rtl.mkdir(parents=True)
    (pylib / "libUTFrontend.so").write_bytes(b"dut-model")
    (pylib / "_UT_Frontend.so").write_bytes(b"python-extension")
    (pylib / "Frontend_offset.yaml").write_text("signals: []\n", encoding="utf-8")
    (rtl / "Frontend.sv").write_text("module Frontend; endmodule\n", encoding="utf-8")
    manifest_path = build_root / "frontend_build_manifest.verilator.json"

    write_frontend_build_manifest(
        manifest_path,
        build_root=build_root,
        dut_source_sha="a" * 40,
        source_tree_dirty=False,
        build_config="frontend-test",
        build_command="make frontend",
        simulator="verilator",
    )
    valid = load_frontend_build_manifest(build_root, simulator="verilator")
    assert valid["build_manifest_status"] == "valid"
    assert valid["dut_source_sha"] == "a" * 40
    assert valid["build_config"] == "frontend-test"

    (pylib / "libUTFrontend.so").write_bytes(b"changed-dut-model")
    invalid = load_frontend_build_manifest(build_root, simulator="verilator")
    assert invalid["build_manifest_status"] == "invalid"
    assert invalid["dut_source_sha"] == "unavailable"
    assert "build_hash_mismatch:dut_build_sha256" in invalid["build_manifest_reasons"]


def test_build_manifests_are_isolated_by_simulator(tmp_path, monkeypatch):
    funcov = tmp_path / "funcov"
    funcov.mkdir()
    monkeypatch.setattr("env.runtime.artifact_provenance._FUNCOV_SV_DIR", funcov)
    (funcov / "bind.sv").write_text("module monitor; endmodule\n")
    build_root = tmp_path / "build-frontend"
    rtl = build_root / "rtl"
    rtl.mkdir(parents=True)
    (rtl / "Frontend.sv").write_text("module Frontend; endmodule\n", encoding="utf-8")

    hierarchy = build_root / "frontend-cm-hier.cfg"
    hierarchy.write_text("-module monitor\n")
    for simulator in ("verilator", "vcs"):
        pylib = build_root / f"pylib-{simulator}" / "Frontend"
        pylib.mkdir(parents=True)
        (pylib / "libUTFrontend.so").write_bytes(f"{simulator}-dut".encode())
        (pylib / "_UT_Frontend.so").write_bytes(f"{simulator}-extension".encode())
        (pylib / "Frontend_offset.yaml").write_text("signals: []\n", encoding="utf-8")
        write_frontend_build_manifest(
            build_root / f"frontend_build_manifest.{simulator}.json",
            build_root=build_root,
            dut_source_sha="a" * 40,
            source_tree_dirty=False,
            build_config=f"frontend-{simulator}",
            build_command=f"make frontend-{simulator}",
            simulator=simulator,
        )

    assert load_frontend_build_manifest(build_root, simulator="verilator")["build_manifest_status"] == "valid"
    assert load_frontend_build_manifest(build_root, simulator="vcs")["build_manifest_status"] == "valid"

    (funcov / "bind.sv").write_text("module changed; endmodule\n")
    hierarchy.write_text("-module changed\n")
    stale = load_frontend_build_manifest(build_root, simulator="vcs")
    assert set(stale["build_manifest_reasons"]) == {
        "build_hash_mismatch:funcov_sv_sha256", "build_hash_mismatch:cm_hier_sha256",
    }
    (build_root / "pylib-vcs" / "Frontend" / "libUTFrontend.so").write_bytes(b"changed-vcs-dut")

    assert load_frontend_build_manifest(build_root, simulator="verilator")["build_manifest_status"] == "valid"
    invalid_vcs = load_frontend_build_manifest(build_root, simulator="vcs")
    assert invalid_vcs["build_manifest_status"] == "invalid"
    assert "build_hash_mismatch:dut_build_sha256" in invalid_vcs["build_manifest_reasons"]


def test_build_manifest_cli_import_does_not_initialize_testbench_packages():
    repo_root = _repo_root()
    tool_path = repo_root / "src/test/python/Frontend/tools/write_frontend_build_manifest.py"

    result = subprocess.run(
        [
            sys.executable,
            "-S",
            "-c",
            "import runpy,sys; runpy.run_path(sys.argv[1], run_name='manifest_import_probe')",
            str(tool_path),
        ],
        check=False,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )

    assert result.returncode == 0, result.stderr


@pytest.mark.parametrize(
    ("mutation", "reason"),
    [
        ({"dut_source_sha": "not-a-git-object"}, "invalid_dut_source_sha"),
        ({"source_tree_dirty": True}, "source_tree_dirty"),
        ({"artifacts": []}, "manifest_artifacts_not_object"),
    ],
)
def test_build_manifest_rejects_malformed_provenance(tmp_path, mutation, reason):
    build_root = tmp_path / "build-frontend"
    pylib = build_root / "pylib-verilator" / "Frontend"
    rtl = build_root / "rtl"
    pylib.mkdir(parents=True)
    rtl.mkdir(parents=True)
    (pylib / "libUTFrontend.so").write_bytes(b"dut-model")
    (pylib / "_UT_Frontend.so").write_bytes(b"python-extension")
    (pylib / "Frontend_offset.yaml").write_text("signals: []\n", encoding="utf-8")
    (rtl / "Frontend.sv").write_text("module Frontend; endmodule\n", encoding="utf-8")
    manifest_path = build_root / "frontend_build_manifest.verilator.json"
    manifest = write_frontend_build_manifest(
        manifest_path,
        build_root=build_root,
        dut_source_sha="a" * 40,
        source_tree_dirty=False,
        build_config="frontend-test",
        build_command="make frontend",
        simulator="verilator",
    )
    manifest.update(mutation)
    manifest_path.write_text(json.dumps(manifest), encoding="utf-8")

    loaded = load_frontend_build_manifest(build_root, simulator="verilator")

    assert loaded["build_manifest_status"] == "invalid"
    assert loaded["dut_source_sha"] == "unavailable"
    assert reason in loaded["build_manifest_reasons"]


def test_recorder_rejects_overrides_that_disagree_with_valid_build_manifest(tmp_path, monkeypatch):
    manifest = {
        "dut_source_sha": "a" * 40,
        "dut_build_sha256": "b" * 64,
        "dut_python_extension_sha256": "c" * 64,
        "generated_rtl_sha256": "d" * 64,
        "signal_contract_sha256": "e" * 64,
        "build_config": "frontend-clean",
        "build_manifest_status": "valid",
        "build_manifest_sha256": "f" * 64,
        "build_manifest_reasons": [],
    }
    manifest_calls = []

    def load_manifest(*_args, **kwargs):
        manifest_calls.append(kwargs)
        return dict(manifest)

    monkeypatch.setattr(functional_coverage_module, "load_frontend_build_manifest", load_manifest)
    monkeypatch.setenv("TB_FRONTEND_SIM", "vcs")
    monkeypatch.setenv("TB_DUT_SOURCE_SHA", "1" * 40)
    monkeypatch.setenv("TB_DUT_BUILD_CONFIG", "frontend-other")

    recorder, _env, _dut = _make_recorder(tmp_path / "mismatch")

    assert recorder.provenance["dut_source_sha"] == "a" * 40
    assert recorder.provenance["dut_source_origin"] == "build_manifest"
    assert recorder.provenance["build_config"] == "frontend-clean"
    assert recorder.provenance["build_manifest_status"] == "invalid"
    assert recorder.provenance["build_manifest_reasons"] == [
        "source_sha_override_mismatch",
        "build_config_override_mismatch",
    ]
    assert manifest_calls[0]["simulator"] == "vcs"
    assert manifest_calls[0]["pylib_dir"].as_posix().endswith("build-frontend/pylib-vcs/Frontend")

    monkeypatch.setenv("TB_DUT_SOURCE_SHA", "A" * 40)
    monkeypatch.setenv("TB_DUT_BUILD_CONFIG", "frontend-clean")
    matching, _env, _dut = _make_recorder(tmp_path / "matching")
    assert matching.provenance["dut_source_sha"] == "a" * 40
    assert matching.provenance["build_manifest_status"] == "valid"
    assert matching.provenance["build_manifest_reasons"] == []


def test_backannotation_uses_explicit_targets_when_tag_does_not_match(tmp_path):
    pilot_path = tmp_path / "pilot.csv"
    testpoint_path = tmp_path / "testpoints.csv"
    dut_path = tmp_path / "dut.funcov.json"
    pilot_path.write_text(
        "Bin_ID,Coverage_Group,Coverpoint,Bin_Name,建议试点用例\n"
        "BIN-501,two_fetch_ftq_eligibility,request_eligibility,eligible_dual,case_a\n",
        encoding="utf-8-sig",
    )
    testpoint_path.write_text(
        "一级测试点,coverage,status,testcase,evidence\n"
        "leaf,\"covergroup two_fetch_ftq_eligibility, coverpoint request_eligibility, bins eligible_dual (BIN-501)\",MODELED,,\n",
        encoding="utf-8-sig",
    )
    dut_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "totally_unrelated_tag",
                "coverage_targets": {
                    "bin_ids": ["BIN-501"],
                    "hit_keys": ["two_fetch_ftq_eligibility::request_eligibility::eligible_dual"],
                    "tp_ids": ["TP-001"],
                },
                **_eligible_artifact_paths("unit-explicit-targets", "case_a"),
                "provenance": _eligible_provenance(),
                "run": _eligible_run("unit-explicit-targets"),
                "stats": {"monitor": {"cycles_total": 10, "error_count": 0}},
                "errors": [],
                "hits": {
                    "two_fetch_ftq_eligibility::request_eligibility::eligible_dual": {
                        "hits": 3,
                        "first_cycle": 7,
                        "last_cycle": 9,
                        "evidence": [],
                    }
                },
            }
        ),
        encoding="utf-8",
    )

    counts = backannotate(
        testpoint_path,
        load_pilot(pilot_path),
        load_artifacts([dut_path]),
        apply=True,
    )
    assert counts["hit"] == 1
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        row = next(csv.DictReader(handle))
    assert row["status"] == "HIT"
    assert "DUT:totally_unrelated_tag:hits=3" in row["evidence"]
    assert "monitor_errors=0" in row["evidence"]


def test_explicit_bin_targets_do_not_expand_through_testcase_name():
    raw = {
        "coverage_targets": {
            "bin_ids": ["BIN-501"],
            "hit_keys": ["group::point::target"],
            "testcases": ["shared_case"],
        }
    }

    assert _target_matches(
        raw,
        "shared_case",
        PilotBin("BIN-501", "group", "point", "target", "shared_case"),
        "BIN-501",
        "group::point::target",
    )
    assert not _target_matches(
        raw,
        "shared_case",
        PilotBin("BIN-502", "group", "point", "other", "shared_case"),
        "BIN-502",
        "group::point::other",
    )


def test_backannotation_audit_reports_targets_and_gate_reasons(tmp_path):
    dut_path = tmp_path / "failed.funcov.json"
    dut_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "audit_case",
                "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
                **_eligible_artifact_paths("unit-audit-failure", "audit_case"),
                "provenance": _eligible_provenance(),
                "run": _eligible_run(
                    "unit-audit-failure",
                    outcome="failed",
                    exit_code=1,
                    checker={
                        "status": "fail",
                        "error_count": 1,
                        "errors": [{"kind": "checker"}],
                    },
                ),
                "stats": {"monitor": {"cycles_total": 8, "error_count": 1}},
                "errors": [{"kind": "REDIRECT_TIMEOUT"}],
                "hits": {},
            }
        ),
        encoding="utf-8",
    )

    audit = build_artifact_audit(load_artifacts([dut_path]))
    assert audit[0]["artifact_tag"] == "audit_case"
    assert audit[0]["target_bin_ids"] == ["BIN-501"]
    assert audit[0]["eligible"] is False
    assert "pytest_outcome:failed" in audit[0]["reasons"]
    assert "monitor_errors:1" in audit[0]["reasons"]


def test_funcov_run_metadata_records_reproduction_identity(tmp_path, monkeypatch):
    testcase_path = tmp_path / "test_case.py"
    asm_path = tmp_path / "case.S"
    bin_path = tmp_path / "case.bin"
    trace_path = tmp_path / "case.trace.jsonl"
    testcase_path.write_text("def test_case():\n    pass\n", encoding="utf-8")
    asm_path.write_text("nop\n", encoding="utf-8")
    bin_path.write_bytes(b"frontend-bin")
    trace_path.write_text('{"pc": 2147483648}\n', encoding="utf-8")

    monkeypatch.setenv("TB_RUN_ID", "unit-reproduction-identity")
    monkeypatch.setenv("TB_RUN_COMMAND", "pytest tests/test_case.py::test_case")
    monkeypatch.setenv("TB_SEED", "0x12")
    monkeypatch.setenv("TB_BACKEND_RANDOM_SEED", "0x34")
    monkeypatch.setenv("TB_ASM_PATH", str(asm_path))
    monkeypatch.setenv("TB_BIN_PATH", str(bin_path))
    monkeypatch.setenv("TB_TRACE_PATH", str(trace_path))
    artifact_root = tmp_path / "run"
    case_log_path = artifact_root / "logs" / "case.log"
    monkeypatch.setenv("TB_ARTIFACT_DIR", str(artifact_root))

    request = SimpleNamespace(
        node=SimpleNamespace(
            nodeid="tests/test_case.py::test_case",
            path=testcase_path,
            rep_call=SimpleNamespace(outcome="passed"),
        )
    )
    env = SimpleNamespace(
        get_errors=lambda: [],
        dut=SimpleNamespace(_frontend_case_log_path=str(case_log_path)),
        config=SimpleNamespace(
            icache=SimpleNamespace(seed=0x56),
            ptw=SimpleNamespace(seed=0x78),
        ),
    )

    metadata = fixtures_module._funcov_run_metadata(request, env)
    execution = metadata["execution"]

    assert metadata["run_id"] == "unit-reproduction-identity"
    assert metadata["outcome"] == "passed"
    assert execution["testcase_path"] == str(testcase_path.resolve())
    assert execution["testcase_sha256"] == hashlib.sha256(testcase_path.read_bytes()).hexdigest()
    assert execution["asm_sha256"] == hashlib.sha256(asm_path.read_bytes()).hexdigest()
    assert execution["bin_sha256"] == hashlib.sha256(bin_path.read_bytes()).hexdigest()
    assert execution["trace_sha256"] == hashlib.sha256(trace_path.read_bytes()).hexdigest()
    assert execution["artifact_root"] == str(artifact_root.resolve())
    assert execution["case_log_path"] == str(case_log_path)
    assert execution["seed"] == 0x12
    assert execution["seeds"] == {
        "test": 0x12,
        "backend": 0x34,
        "icache": 0x56,
        "ptw": 0x78,
    }


def test_backannotation_gate_requires_reproducible_run_metadata(tmp_path):
    artifact_path = tmp_path / "missing-execution.funcov.json"
    artifact_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "missing_execution",
                "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
                "provenance": _eligible_provenance(),
                "run": {
                    "run_id": "unit-missing-execution",
                    "pytest_outcome": "passed",
                    "exit_code": 0,
                    "checker": {"status": "pass", "error_count": 0, "errors": []},
                },
                "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
                "errors": [],
                "hits": {},
            }
        ),
        encoding="utf-8",
    )

    reasons = build_artifact_audit(load_artifacts([artifact_path]))[0]["reasons"]

    for field in (
        "testcase_nodeid",
        "testcase_path",
        "testcase_sha256",
        "run_command",
        "artifact_root",
        "case_log_path",
        "funcov_path",
        "seed",
    ):
        assert f"missing_run_metadata:{field}" in reasons
    for field in ("test", "backend", "icache", "ptw"):
        assert f"missing_run_seed:{field}" in reasons


@pytest.mark.parametrize(
    ("coverage_targets", "expected_reason"),
    [
        (None, "missing_coverage_targets"),
        ({}, "missing_coverage_targets:bin_ids"),
        ({"bin_ids": []}, "missing_coverage_targets:bin_ids"),
        ({"bin_ids": ["not-a-bin"]}, "invalid_coverage_targets:bin_ids=not-a-bin"),
    ],
)
def test_backannotation_gate_requires_explicit_bin_targets(
    tmp_path, coverage_targets, expected_reason
):
    artifact_path = tmp_path / "missing-targets.funcov.json"
    artifact = {
        "artifact_schema_version": 2,
        "artifact_tag": "case_a_test_bin_trace",
        **_eligible_artifact_paths("unit-explicit-bin-targets", "case_a"),
        "provenance": _eligible_provenance(),
        "run": _eligible_run("unit-explicit-bin-targets"),
        "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
        "errors": [],
        "hits": {},
    }
    if coverage_targets is not None:
        artifact["coverage_targets"] = coverage_targets
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]

    assert audit["eligible"] is False
    assert expected_reason in audit["reasons"]


def test_backannotation_gate_requires_bin_trace_input_identity(tmp_path):
    artifact_path = tmp_path / "bin-trace.funcov.json"
    artifact_root = tmp_path / "unit-bin-trace-inputs"
    artifact = {
        "artifact_schema_version": 2,
        "testcase_name": "test_bin_trace",
        "artifact_tag": "case_test_bin_trace",
        "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
        **_eligible_artifact_paths("unit-bin-trace-inputs"),
        "provenance": _eligible_provenance(),
        "run": _eligible_run("unit-bin-trace-inputs"),
        "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
        "errors": [],
        "hits": {},
    }
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]

    assert audit["eligible"] is False
    for field in ("bin_path", "bin_sha256", "trace_path", "trace_sha256"):
        assert f"missing_run_metadata:{field}" in audit["reasons"]

    artifact["run"].update(
        {
            "bin_path": str(artifact_root / "inputs" / "case.bin"),
            "trace_path": str(artifact_root / "inputs" / "case.trace.jsonl"),
        }
    )
    Path(artifact["run"]["bin_path"]).parent.mkdir(parents=True, exist_ok=True)
    Path(artifact["run"]["trace_path"]).parent.mkdir(parents=True, exist_ok=True)
    Path(artifact["run"]["bin_path"]).write_bytes(b"bin")
    Path(artifact["run"]["trace_path"]).write_text("{}\n", encoding="utf-8")
    artifact["run"]["bin_sha256"] = hashlib.sha256(
        Path(artifact["run"]["bin_path"]).read_bytes()
    ).hexdigest()
    artifact["run"]["trace_sha256"] = hashlib.sha256(
        Path(artifact["run"]["trace_path"]).read_bytes()
    ).hexdigest()
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]
    assert audit["eligible"] is True
    assert audit["reasons"] == []


@pytest.mark.parametrize("field", ["waveform_path", "line_coverage_path", "case_log_path", "funcov_path"])
def test_backannotation_gate_rejects_artifact_outside_run(tmp_path, field):
    run_id = f"unit-outside-{field}"
    artifact = {
        "artifact_schema_version": 2,
        "artifact_tag": "outside_run",
        "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
        **_eligible_artifact_paths(run_id),
        "provenance": _eligible_provenance(),
        "run": _eligible_run(run_id),
        "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
        "errors": [],
        "hits": {},
    }
    if field in artifact:
        artifact[field] = f"/tmp/outside/{field}"
    else:
        artifact["run"][field] = f"/tmp/outside/{field}"
    artifact_path = tmp_path / f"outside-{field}.funcov.json"
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]

    assert audit["eligible"] is False
    assert f"artifact_outside_run:{field}" in audit["reasons"]


@pytest.mark.parametrize("field", ["waveform_path", "line_coverage_path", "case_log_path", "funcov_path"])
def test_backannotation_gate_requires_artifact_files_to_exist(tmp_path, field):
    run_id = f"unit-missing-{field}"
    artifact = {
        "artifact_schema_version": 2,
        "artifact_tag": "missing_file",
        "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
        **_eligible_artifact_paths(run_id),
        "provenance": _eligible_provenance(),
        "run": _eligible_run(run_id),
        "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
        "errors": [],
        "hits": {},
    }
    missing_path = Path(artifact[field] if field in artifact else artifact["run"][field])
    missing_path.unlink()
    artifact_path = tmp_path / f"missing-{field}.funcov.json"
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]

    assert audit["eligible"] is False
    assert f"missing_artifact_file:{field}" in audit["reasons"]


@pytest.mark.parametrize("field", ["waveform_path", "line_coverage_path", "funcov_path"])
def test_backannotation_gate_rejects_empty_evidence_files(tmp_path, field):
    run_id = f"unit-empty-{field}"
    artifact = {
        "artifact_schema_version": 2,
        "artifact_tag": "empty_file",
        "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
        **_eligible_artifact_paths(run_id),
        "provenance": _eligible_provenance(),
        "run": _eligible_run(run_id),
        "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
        "errors": [],
        "hits": {},
    }
    empty_path = Path(artifact[field] if field in artifact else artifact["run"][field])
    empty_path.write_bytes(b"")
    artifact_path = tmp_path / f"empty-{field}.funcov.json"
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]

    assert audit["eligible"] is False
    assert f"empty_artifact_file:{field}" in audit["reasons"]


@pytest.mark.parametrize(
    ("mutation", "expected_reason"),
    [
        ("delete", "missing_input_file:testcase_path"),
        ("rewrite", "input_sha256_mismatch:testcase_path"),
    ],
)
def test_backannotation_gate_revalidates_testcase_identity(
    tmp_path, mutation, expected_reason
):
    run_id = f"unit-testcase-identity-{mutation}"
    artifact = {
        "artifact_schema_version": 2,
        "artifact_tag": "testcase_identity",
        "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
        **_eligible_artifact_paths(run_id),
        "provenance": _eligible_provenance(),
        "run": _eligible_run(run_id),
        "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
        "errors": [],
        "hits": {},
    }
    testcase_path = Path(artifact["run"]["testcase_path"])
    if mutation == "delete":
        testcase_path.unlink()
    else:
        testcase_path.write_text("def test_case():\n    assert False\n", encoding="utf-8")
    artifact_path = tmp_path / f"testcase-{mutation}.funcov.json"
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]

    assert audit["eligible"] is False
    assert expected_reason in audit["reasons"]


@pytest.mark.parametrize(
    ("payload", "expected_reason"),
    [
        ("[]", "artifact_root_not_object"),
        ("{", "artifact_read_error:JSONDecodeError"),
    ],
)
def test_backannotation_audit_rejects_malformed_artifact_without_crashing(
    tmp_path, payload, expected_reason
):
    artifact_path = tmp_path / "malformed.funcov.json"
    artifact_path.write_text(payload, encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))

    assert audit[0]["kind"] == "invalid"
    assert audit[0]["eligible"] is False
    assert audit[0]["reasons"] == [expected_reason]


def test_backannotation_audit_rejects_malformed_nested_metadata(tmp_path):
    artifact_path = tmp_path / "malformed-nested.funcov.json"
    artifact_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
                "provenance": [],
                "run": [],
                "checker": [],
                "errors": "malformed-error-container",
                "hits": [],
            }
        ),
        encoding="utf-8",
    )

    audit = build_artifact_audit(load_artifacts([artifact_path]))

    assert audit[0]["kind"] == "dut"
    assert audit[0]["eligible"] is False
    assert "missing_provenance:dut_source_sha" in audit[0]["reasons"]
    assert "missing_run_id" in audit[0]["reasons"]
    assert "funcov_errors:1" in audit[0]["reasons"]


def test_backannotation_rejects_stale_compatibility_signature(tmp_path):
    dut_path = tmp_path / "stale-signature.funcov.json"
    provenance = _eligible_provenance()
    provenance["toolchain"] = "python-other"
    dut_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "stale_signature",
                "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
                **_eligible_artifact_paths("unit-stale-signature", "stale"),
                "provenance": provenance,
                "run": _eligible_run("unit-stale-signature"),
                "stats": {"monitor": {"cycles_total": 8, "error_count": 0}},
                "errors": [],
                "hits": {},
            }
        ),
        encoding="utf-8",
    )

    audit = build_artifact_audit(load_artifacts([dut_path]))

    assert audit[0]["eligible"] is False
    assert "compatibility_signature_mismatch" in audit[0]["reasons"]


@pytest.mark.parametrize(
    ("field", "expected_reason"),
    [
        ("registry_sha256", "registry_version_mismatch"),
        ("sampler_sha256", "sampler_version_mismatch"),
        ("verification_env_sha256", "verification_env_version_mismatch"),
    ],
)
def test_backannotation_rejects_current_model_version_drift(
    tmp_path, field, expected_reason
):
    run_id = f"unit-version-drift-{field}"
    provenance = _eligible_provenance()
    provenance[field] = "0" * 64
    _resign_provenance(provenance)
    artifact = {
        "artifact_schema_version": 2,
        "artifact_tag": "version_drift",
        "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
        **_eligible_artifact_paths(run_id),
        "provenance": provenance,
        "run": _eligible_run(run_id),
        "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
        "errors": [],
        "hits": {},
    }
    artifact_path = tmp_path / f"{field}.funcov.json"
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]

    assert audit["eligible"] is False
    assert expected_reason in audit["reasons"]
    assert "compatibility_signature_mismatch" not in audit["reasons"]


def test_backannotation_rejects_tampered_definitions(tmp_path):
    run_id = "unit-tampered-definitions"
    artifact = {
        "artifact_schema_version": 2,
        "artifact_tag": "tampered_definitions",
        "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
        **_eligible_artifact_paths(run_id),
        "provenance": _eligible_provenance(),
        "run": _eligible_run(run_id),
        "stats": {"monitor": {"cycles_total": 1, "error_count": 0}},
        "errors": [],
        "hits": {},
    }
    artifact["definitions"] = [{"bin_id": "BIN-501", "bin_name": "changed"}]
    artifact_path = tmp_path / "tampered-definitions.funcov.json"
    artifact_path.write_text(json.dumps(artifact), encoding="utf-8")

    audit = build_artifact_audit(load_artifacts([artifact_path]))[0]

    assert audit["eligible"] is False
    assert "definitions_sha256_mismatch" in audit["reasons"]


def test_backannotation_tool_distinguishes_model_dut_and_manual_close(tmp_path):
    pilot_path = tmp_path / "pilot.csv"
    testpoint_path = tmp_path / "testpoints.csv"
    model_path = tmp_path / "model.funcov.json"
    dut_path = tmp_path / "dut.funcov.json"

    pilot_path.write_text(
        "Bin_ID,Coverage_Group,Coverpoint,Bin_Name,建议试点用例\n"
        "BIN-501,two_fetch_ftq_eligibility,request_eligibility,eligible_dual,case_a\n",
        encoding="utf-8-sig",
    )
    testpoint_path.write_text(
        "一级测试点,coverage,status,testcase,evidence\n"
        "leaf,\"covergroup two_fetch_ftq_eligibility, coverpoint request_eligibility, bins eligible_dual (BIN-501)\",MODELED,,\n",
        encoding="utf-8-sig",
    )
    hit = {"two_fetch_ftq_eligibility::request_eligibility::eligible_dual": {"hits": 3}}
    model_path.write_text(
        json.dumps(
            {
                "artifact_tag": "case_a_unit",
                "stats": {"monitor": {"cycles_total": 0}},
                "hits": {next(iter(hit)): {"hits": 9}},
            }
        ),
        encoding="utf-8",
    )
    dut_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "case_a_test_bin_trace",
                "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
                **_eligible_artifact_paths("unit-model-dut-close", "case_a"),
                "provenance": _eligible_provenance(),
                "run": _eligible_run("unit-model-dut-close"),
                "stats": {"monitor": {"cycles_total": 10, "error_count": 0}},
                "errors": [],
                "hits": hit,
            }
        ),
        encoding="utf-8",
    )

    pilot = load_pilot(pilot_path)
    artifacts = load_artifacts([model_path, dut_path])
    assert backannotate(testpoint_path, pilot, artifacts, apply=True)["hit"] == 1
    assert b"\r\n" not in testpoint_path.read_bytes()
    with testpoint_path.open(encoding="utf-8-sig", newline="") as f:
        row = next(csv.DictReader(f))
    assert row["status"] == "HIT"
    assert "MODEL:case_a_unit" in row["evidence"]
    assert "DUT:case_a_test_bin_trace:hits=3" in row["evidence"]

    row["status"] = "CLOSED"
    with testpoint_path.open("w", encoding="utf-8-sig", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=row.keys())
        writer.writeheader()
        writer.writerow(row)
    assert backannotate(testpoint_path, pilot, [], apply=True)["closed_preserved"] == 1
    with testpoint_path.open(encoding="utf-8-sig", newline="") as f:
        assert next(csv.DictReader(f))["status"] == "CLOSED"

    with testpoint_path.open("a", encoding="utf-8") as f:
        f.write(
            "duplicate,\"covergroup two_fetch_ftq_eligibility, coverpoint request_eligibility, bins eligible_dual (BIN-501)\",MODELED,,\n"
        )
    with pytest.raises(ValueError, match="already owned"):
        validate_mapping(testpoint_path, pilot)


def test_backannotation_bin_prefix_preserves_unscoped_rows(tmp_path):
    pilot_path = tmp_path / "pilot.csv"
    testpoint_path = tmp_path / "testpoints.csv"
    pilot_path.write_text(
        "Bin_ID,Coverage_Group,Coverpoint,Bin_Name,建议试点用例\n"
        "BIN-501,group_a,point_a,bin_a,case_a\n"
        "BIN-601,group_b,point_b,bin_b,case_b\n",
        encoding="utf-8-sig",
    )
    testpoint_path.write_text(
        "一级测试点,coverage,status,testcase,evidence\n"
        "leaf_a,\"covergroup group_a, coverpoint point_a, bins bin_a (BIN-501)\",MODELED,case_a,\n"
        "leaf_b,\"covergroup group_b, coverpoint point_b, bins bin_b (BIN-601)\",HIT,case_b,existing DUT evidence\n",
        encoding="utf-8-sig",
    )

    counts = backannotate(
        testpoint_path,
        load_pilot(pilot_path, bin_prefix="BIN-5"),
        [],
        apply=True,
        bin_prefix="BIN-5",
    )

    assert counts["model"] == 1
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.DictReader(handle))
    assert rows[1]["status"] == "HIT"
    assert rows[1]["evidence"] == "existing DUT evidence"


def test_backannotation_can_skip_testpoint_structure_errors(tmp_path, capsys):
    pilot_path = tmp_path / "pilot.csv"
    testpoint_path = tmp_path / "testpoints.csv"
    dut_path = tmp_path / "dut.funcov.json"
    pilot_path.write_text(
        "Bin_ID,Coverage_Group,Coverpoint,Bin_Name,建议试点用例\n"
        "BIN-501,two_fetch_ftq_eligibility,request_eligibility,eligible_dual,case_a\n"
        "BIN-502,two_fetch_ftq_eligibility,request_eligibility,eligible_single,case_b\n",
        encoding="utf-8-sig",
    )
    testpoint_path.write_text(
        "一级测试点,coverage,status,testcase,evidence\n"
        "leaf_a,\"covergroup two_fetch_ftq_eligibility, coverpoint request_eligibility, bins eligible_dual (BIN-501)\",MODELED,,\n"
        "bad_leaf,not-a-canonical-reference,MODELED,,keep_me\n"
        "leaf_b,\"covergroup two_fetch_ftq_eligibility, coverpoint request_eligibility, bins eligible_single (BIN-502)\",MODELED,,\n",
        encoding="utf-8-sig",
    )
    dut_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "case_b_test_bin_trace",
                "coverage_targets": {"bin_ids": ["BIN-502"], "hit_keys": []},
                **_eligible_artifact_paths("unit-skip-structure-errors", "case_b"),
                "provenance": _eligible_provenance(),
                "run": _eligible_run("unit-skip-structure-errors"),
                "stats": {"monitor": {"cycles_total": 10, "error_count": 0}},
                "errors": [],
                "hits": {
                    "two_fetch_ftq_eligibility::request_eligibility::eligible_single": {
                        "hits": 2
                    }
                },
            }
        ),
        encoding="utf-8",
    )
    pilot = load_pilot(pilot_path)
    artifacts = load_artifacts([dut_path])

    with pytest.raises(
        ValueError, match="leaf must bind exactly one covergroup/coverpoint"
    ):
        backannotate(testpoint_path, pilot, artifacts, apply=True)

    counts = backannotate(
        testpoint_path,
        pilot,
        artifacts,
        apply=True,
        allow_testpoint_structure_errors=True,
    )

    assert counts["hit"] == 1
    assert counts["structure_errors"] == 1
    assert counts["structure_skipped_lines"] == 1
    assert (
        "line 3: leaf must bind exactly one covergroup/coverpoint"
        in capsys.readouterr().err
    )
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.DictReader(handle))
    assert rows[0]["status"] == "MODELED"
    assert rows[1]["coverage"] == "not-a-canonical-reference"
    assert rows[1]["evidence"] == "keep_me"
    assert rows[2]["status"] == "HIT"
    assert rows[2]["testcase"] == "case_b"
    assert "DUT:case_b_test_bin_trace:hits=2" in rows[2]["evidence"]


def test_backannotation_rejects_hit_from_failed_dut_artifact(tmp_path):
    pilot_path = tmp_path / "pilot.csv"
    testpoint_path = tmp_path / "testpoints.csv"
    failed_path = tmp_path / "failed.funcov.json"
    pilot_path.write_text(
        "Bin_ID,Coverage_Group,Coverpoint,Bin_Name,建议试点用例\n"
        "BIN-501,two_fetch_ftq_eligibility,request_eligibility,eligible_dual,case_a\n",
        encoding="utf-8-sig",
    )
    testpoint_path.write_text(
        "一级测试点,coverage,status,testcase,evidence\n"
        "leaf,\"covergroup two_fetch_ftq_eligibility, coverpoint request_eligibility, bins eligible_dual (BIN-501)\",MODELED,,\n",
        encoding="utf-8-sig",
    )
    failed_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "case_a_test_bin_trace",
                "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
                **_eligible_artifact_paths("unit-failed-target", "case_a"),
                "provenance": _eligible_provenance(),
                "run": _eligible_run(
                    "unit-failed-target",
                    outcome="failed",
                    exit_code=1,
                    checker={
                        "status": "fail",
                        "error_count": 1,
                        "errors": [{"kind": "checker"}],
                    },
                ),
                "stats": {"monitor": {"cycles_total": 10, "error_count": 1}},
                "errors": [{"kind": "REDIRECT_RECOVERY_TARGET_MISMATCH"}],
                "hits": {"two_fetch_ftq_eligibility::request_eligibility::eligible_dual": {"hits": 3}},
            }
        ),
        encoding="utf-8",
    )

    counts = backannotate(
        testpoint_path,
        load_pilot(pilot_path),
        load_artifacts([failed_path]),
        apply=True,
    )
    assert counts["hit"] == 0
    assert counts["failed"] == 1
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        row = next(csv.DictReader(handle))
    assert row["status"] == "PARTIAL"
    assert "DUT_REJECTED:case_a_test_bin_trace" in row["evidence"]
    assert "monitor_errors:1" in row["evidence"]


def test_backannotation_rejects_legacy_group_bin_hit_key(tmp_path):
    pilot_path = tmp_path / "pilot.csv"
    testpoint_path = tmp_path / "testpoints.csv"
    dut_path = tmp_path / "dut.funcov.json"
    pilot_path.write_text(
        "Bin_ID,Coverage_Group,Coverpoint,Bin_Name,建议试点用例\n"
        "BIN-501,two_fetch_ftq_eligibility,request_eligibility,eligible_dual,case_a\n",
        encoding="utf-8-sig",
    )
    testpoint_path.write_text(
        "一级测试点,coverage,status,testcase,evidence\n"
        "leaf,\"covergroup two_fetch_ftq_eligibility, coverpoint request_eligibility, bins eligible_dual (BIN-501)\",MODELED,,\n",
        encoding="utf-8-sig",
    )
    dut_path.write_text(
        json.dumps(
            {
                "artifact_schema_version": 2,
                "artifact_tag": "case_a_test_bin_trace",
                "coverage_targets": {"bin_ids": ["BIN-501"], "hit_keys": []},
                **_eligible_artifact_paths("unit-passing-target", "case_a"),
                "provenance": _eligible_provenance(),
                "run": _eligible_run("unit-passing-target"),
                "stats": {"monitor": {"cycles_total": 10, "error_count": 0}},
                "errors": [],
                "hits": {"two_fetch_ftq_eligibility::eligible_dual": {"hits": 3}},
            }
        ),
        encoding="utf-8",
    )

    counts = backannotate(
        testpoint_path,
        load_pilot(pilot_path),
        load_artifacts([dut_path]),
        apply=True,
    )
    assert counts["hit"] == 0
    assert counts["failed"] == 1
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        row = next(csv.DictReader(handle))
    assert row["status"] == "PARTIAL"
    assert "DUT_REJECTED:case_a_test_bin_trace:legacy_hit_key" in row["evidence"]


@pytest.mark.parametrize(
    "meta,bank,way,mmio,expected",
    [
        (0, 1, 2, 1, "insufficient_meta"),
        (1, 1, 2, 1, "data_bank_conflict"),
        (1, 4, 2, 1, "mmio"),
        (1, 1, 4, 0, "itlb_exception"),
        (1, None, 2, 1, None),
    ],
)
def test_waylookup_fallback_priority_across_sets(tmp_path, meta, bank, way, mmio, expected):
    recorder, env, dut = _make_recorder(tmp_path)
    dut.set_key("main_s0_fire", 1)
    dut.set_key("way_req1_valid", 1)
    dut.set_key("way_real_two", 0)
    dut.set_key("main_wli1_valid", meta)
    for req in range(2):
        dut.set_key(f"main_wli{req}_is_mmio", mmio * req)
        dut.set_key(f"main_wli{req}_itlb_exception", req)
        for line in range(2):
            dut.set_key(f"main_wli{req}_vset{line}", req * 2 + line)
            dut.set_key(f"main_way{req}_{line}", 2 if not req else way)
            mask = (1 if not req else bank) if line else 0
            if mask is not None:
                dut.set_key(f"main_bank{req}_{line}", mask)
    sample_two_fetch_coverage(recorder, env, 1)
    for reason in ("insufficient_meta", "data_bank_conflict", "mmio", "itlb_exception"):
        assert recorder.key_hit("two_fetch_waylookup_block_reason", reason) == (reason == expected)
