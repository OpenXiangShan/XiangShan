import csv
import hashlib
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path
from types import SimpleNamespace

import pytest

import env.funcov.recorder as functional_coverage_module
from env.funcov.py.ftq.sampler import (
    TWO_FETCH_COVERPOINTS,
    TWO_FETCH_SAMPLER_BIN_KEYS,
    _TWO_FETCH_SIGNALS,
)
from env.funcov.py.ftq.two_fetch_funcov import _tf_ptr_at_or_after, _tf_read
from env.runtime.artifact_provenance import load_frontend_build_manifest, write_frontend_build_manifest
from env.funcov.runtime_context import (
    FrontendFuncovSampleHub,
    current_funcov_sampler_sha256,
    current_verification_environment_sha256,
    default_pilot_csv_path,
)
from env.funcov.toffee_bridge import ToffeeCoverageSink
from env.runtime.pylib import frontend_offset_path
from tools.backannotate_funcov import (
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


@pytest.mark.parametrize("valid,ready,second,prefetch,prefetch_ready,real_two", [
    (0, 1, 0, 1, 0, 0),
    (1, 0, 1, 0, 1, 0),
    (1, 1, 0, 0, 0, 0),
    (1, 1, 1, 0, 0, 1),
    (None, None, None, None, None, None),
])
def test_ftq_ingress_reads_live_signal_not_toggle(tmp_path, valid, ready, second, prefetch, prefetch_ready, real_two):
    recorder, _env, dut = _make_recorder(tmp_path)
    # Drive the interface independently of the sampler's key-to-pin table.
    main = "io_fromFtq_toMainPipe_"
    pins = (
        (main + "valid", valid, ("ftq_valid", "way_out_valid")),
        (main + "ready", ready, ("ftq_ready", "way_out_ready")),
        (main + "bits_req_1_valid", second, ("ftq_req1_valid", "way_req1_valid")),
        (main + "bits_req_0_vAddr_0_addr", 0x40000000, ("ftq_req0_start",)),
        (main + "bits_req_1_vAddr_0_addr", 0x40000010, ("ftq_req1_start",)),
        (main + "bits_req_0_ftqIdx_flag", 0, ("ftq_req0_ftq_flag",)),
        (main + "bits_req_1_ftqIdx_flag", 1, ("ftq_req1_ftq_flag",)),
        (main + "bits_req_0_ftqIdx_value", 63, ("ftq_req0_ftq_value",)),
        (main + "bits_req_1_ftqIdx_value", 0, ("ftq_req1_ftq_value",)),
        (main + "bits_req_0_endPosition", 15, ("ftq_req0_end",)),
        (main + "bits_req_1_endPosition", 7, ("ftq_req1_end",)),
        (main + "bits_req_0_hasBackendException", 0, ("ftq_req0_exception",)),
        ("io_fromFtq_toPrefetch_valid", prefetch, ("prefetch_valid",)),
        ("io_fromFtq_toPrefetch_ready", prefetch_ready, ("prefetch_ready",)),
        ("io_toFtq_fromMainPipe_realTwoFetchValid", real_two, ("way_real_two",)),
    )
    for name, value, _ in pins:
        dut.set("Frontend_top.Frontend.inner_icache.__Vtogcov__" + name, 1 if valid is None else value ^ 1)
        if valid is not None:
            dut.set("inner_icache." + name, value)
    for _, value, keys in pins:
        for key in keys:
            assert _tf_read(recorder, key) == (None if valid is None else value), key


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


def test_compressed_cfvec_uses_expanded_instruction_for_cfi_classification(tmp_path):
    from env.funcov import _classify_cfi_kind

    assert _classify_cfi_kind(0x0000006F, True) == "jal"
    assert _classify_cfi_kind(0x00000063, True) == "branch"
    assert _classify_cfi_kind(0x00008067, True) == "jalr"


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


def test_two_fetch_backannotation_matches_registry_and_sampler():
    repo_root = _repo_root()
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    with pilot_path.open(encoding="utf-8-sig", newline="") as f:
        pilot_rows = [row for row in csv.DictReader(f) if row["Coverage_Group"] in TWO_FETCH_COVERPOINTS]
    assert {
        (row["Coverage_Group"], row["Coverpoint"], row["Bin_Name"])
        for row in pilot_rows
    } == {
        (group, TWO_FETCH_COVERPOINTS[group], bin_name)
        for group, bin_name in TWO_FETCH_SAMPLER_BIN_KEYS
    }

    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )
    from tests.py.jiabowen.sv_mapping import check_sv_mapping

    expected = {row["TP_ID"] for row in pilot_rows}
    assert len(expected) == len(pilot_rows)
    mapped = []
    with testpoint_path.open(encoding="utf-8-sig", newline="") as stream:
        for row in csv.DictReader(stream):
            if row["TP_ID"] in expected:
                check_sv_mapping(row["coverage"])
                mapped.append(row["TP_ID"])
    assert sorted(mapped) == sorted(expected)


def test_frontend_runners_keep_artifacts_scoped_to_one_run(tmp_path):
    scripts = _frontend_root() / "scripts"
    run = tmp_path / "run"
    binary = tmp_path / "sample.bin"
    asm = tmp_path / "sample.S"
    binary.touch()
    asm.touch()
    trace = run / "inputs/sample.trace.jsonl"
    trace.parent.mkdir(parents=True)
    trace.write_text("{}\n")
    env = {k: v for k, v in os.environ.items() if not k.startswith("TB_")}
    env.update(TB_ARTIFACT_DIR=str(run), TB_SKIP_NEMU="1", TB_RUN_DUT="0")

    pipeline = ["bash", scripts / "run_bin_trace_pipeline.sh", binary]
    result = subprocess.run(pipeline, env=env, text=True, capture_output=True, check=True)
    assert str(trace) in result.stdout
    assert str(run / "inputs/sample.nemu.log") in result.stdout

    existing = run / "coverage/previous.dat"
    existing.parent.mkdir(exist_ok=True)
    existing.write_text("previous")
    for command in (pipeline, ["bash", scripts / "run_baremode_asm_bin_trace.sh", asm],
                    ["bash", scripts / "asm_to_jsonl.sh", asm]):
        result = subprocess.run(command, env=env, text=True, capture_output=True)
        assert result.returncode == 2 and "refusing to overwrite" in result.stderr, result.stderr
        assert existing.read_text() == "previous"

    for command, required in (([sys.executable, scripts / "report_raw_code_coverage.py"], "--data-dir"),
                              (["bash", scripts / "gen_coverage_html.sh"], "coverage input")):
        result = subprocess.run(command, env=env, text=True, capture_output=True)
        assert result.returncode == 2 and required in result.stderr, result.stderr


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
