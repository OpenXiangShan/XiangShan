"""Synthetic coverage fixture shared by offline tests."""
import hashlib
import json

import pytest

from .native_funcov_adapter import _json_sha


def _write(path, payload):
    path.write_text(json.dumps(payload))
    return hashlib.sha256(path.read_bytes()).hexdigest()


@pytest.fixture
def native(tmp_path):
    execution = {"seeds": {"test": 12, "backend": 34}, "run_command": "test-only"}
    for kind in ("asm", "bin", "trace"):
        p = tmp_path / kind
        p.write_bytes(b"synthetic input")
        execution[kind + "_path"] = str(p)
        execution[kind + "_sha256"] = hashlib.sha256(p.read_bytes()).hexdigest()
    raw = {"groups": [{"name": "g", "points": [{"name": "p", "dynamic_bin": False,
            "bins": [{"name": "hit", "hints": 2}, {"name": "miss", "hints": 0}]}]}],
           "bin_num_total": 2,
           "run_metadata": {"run_id": "case", "outcome": "passed", "exit_code": 0,
                            "checker": {"status": "pass", "error_count": 0, "errors": []},
                            "execution": execution}}
    definitions = [{"bin_id": "test-" + name, "coverage_group": "g", "coverpoint": "p",
                    "bin_name": name} for name in ("hit", "miss")]
    provenance = {k: "a" * 64 for k in (
        "compatibility_signature", "build_manifest_sha256", "dut_build_sha256",
        "dut_python_extension_sha256", "generated_rtl_sha256", "signal_contract_sha256",
        "registry_sha256", "sampler_sha256", "verification_env_sha256")}
    provenance.update(dut_source_sha="b" * 40, definitions_sha256=_json_sha(definitions),
                      build_manifest_status="valid")
    contract = {"definitions": definitions, "provenance": provenance,
                "minimum_dynamic_instructions": 5000}
    timeline = {"scenario_id": "case", "program_map_binary_sha256": execution["bin_sha256"],
                "timing_plan": {"timing_seed": 34}, "execution_status": "REALIZED",
                "dropped_timeline_events": 0,
                "details": {"monitor_errors": 0, "translation_oracle_error_count": 0,
                            "translation_oracle_errors": [], "golden_entries": 6526,
                            "golden_cursor": 6526}}
    return tmp_path, raw, contract, timeline
