#!/usr/bin/env python3
"""Contract tests for the perf-trigger native GSIM validation gate."""
from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import tempfile
import unittest

import verify_perf_trigger_gsim as verifier


ROOT = Path(__file__).resolve().parents[1]


def write_bytes(path: Path, value: bytes) -> str:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(value)
    return hashlib.sha256(value).hexdigest()


class PerfTriggerGsimValidationTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.spec = Path(self.temp.name) / "spec"
        self.emu_sha = write_bytes(self.spec / "emu-gsim", b"optimized-emu")
        write_bytes(self.spec / "riscv64-nemu-interpreter-so", b"dual-nemu")
        self.workload = Path(self.temp.name) / "coremark.bin"
        self.workload_sha = write_bytes(self.workload, b"coremark-workload")
        self.phases = []
        for hart, cpu in ((0, 4), (1, 6)):
            phase = self.spec / "bolt" / f"hart{hart}"
            sample = phase / "perf.data"
            profile = phase / "perf.fdata"
            write_bytes(sample, f"sample{hart}".encode())
            profile_sha = write_bytes(profile, f"profile{hart}".encode())
            write_bytes(phase / "stdout.log", f"Core-{hart} instrCnt = 5000\n".encode())
            write_bytes(phase / "stderr.log", b"")
            self.phases.append({
                "active_hart": hart,
                "host_cpu": cpu,
                "started": 10.0 + hart,
                "finished": 30.0 + hart,
                "method": "sampling",
                "profile": str(profile),
                "profile_sha256": profile_sha,
            })
        self.training_path = self.spec / "bolt" / "training.json"
        self.training = {
            "status": "passed",
            "cores": 2,
            "requested_training_jobs": 2,
            "training_jobs": 2,
            "max_cycles_per_hart": 400000,
            "binding": {"workload": str(self.workload), "workload_sha256": self.workload_sha},
            "parallelism_scope": "independent EMU processes; one active guest hart each",
            "phases": self.phases,
        }
        self.save_training()
        pgo = {
            "status": "passed",
            "method": "BOLT",
            "active_harts": [0, 1],
            "emu_sha256": self.emu_sha,
            "training": str(self.training_path),
            "training_sha256": hashlib.sha256(self.training_path.read_bytes()).hexdigest(),
        }
        self.write_json(self.spec / "pgo-validation.json", pgo)
        self.write_json(self.spec / "build-validation.json", {
            "status": "static_validated",
            "emulator": "gsim",
            "llc": "ZhuJiang",
            "num_cores": 2,
            "emu_sha256": self.emu_sha,
            "nemu": {"capability": "multi-core"},
            "pgo_validation": pgo,
        })
        self.write_json(self.spec / "gsim-environment.json", {
            "status": "PASS",
            "reset_chunk": {"requested": 4096, "verified": True},
            "printf_chunk": {"requested": 64, "verified": True},
        })
        self.args = argparse.Namespace(
            spec_dir=self.spec,
            xiangshan_dir=ROOT,
            config="DefaultConfig",
            num_cores=2,
            llc="ZhuJiang",
            reset_chunk=4096,
            printf_chunk=64,
            training_jobs=2,
            max_cycles=400000,
            pgo_workload=self.workload,
        )

    @staticmethod
    def write_json(path: Path, value: dict) -> None:
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(json.dumps(value))

    def save_training(self) -> None:
        self.write_json(self.training_path, self.training)

    def refresh_training_proof(self) -> None:
        pgo_path = self.spec / "pgo-validation.json"
        pgo = json.loads(pgo_path.read_text())
        pgo["training_sha256"] = hashlib.sha256(self.training_path.read_bytes()).hexdigest()
        self.write_json(pgo_path, pgo)
        build_path = self.spec / "build-validation.json"
        build = json.loads(build_path.read_text())
        build["pgo_validation"] = pgo
        self.write_json(build_path, build)

    def test_accepts_parallel_per_hart_perf_and_bolt_proof(self) -> None:
        result = verifier.verify(self.args)
        self.assertEqual(result["status"], "PASS")
        self.assertEqual(result["training_method"], "Linux perf sampling per hart")
        self.assertGreater(result["parallel_training_overlap_seconds"], 0)

    def test_rejects_instrumentation_fallback(self) -> None:
        self.training["phases"][1]["method"] = "instrumentation"
        self.save_training()
        self.refresh_training_proof()
        with self.assertRaisesRegex(ValueError, "Linux perf sampling"):
            verifier.verify(self.args)

    def test_rejects_non_overlapping_hart_training(self) -> None:
        self.training["phases"][1]["started"] = 31.0
        self.training["phases"][1]["finished"] = 40.0
        self.save_training()
        self.refresh_training_proof()
        with self.assertRaisesRegex(ValueError, "no execution overlap"):
            verifier.verify(self.args)

    def test_rejects_single_hart_proof(self) -> None:
        pgo_path = self.spec / "pgo-validation.json"
        pgo = json.loads(pgo_path.read_text())
        pgo["active_harts"] = [0]
        self.write_json(pgo_path, pgo)
        with self.assertRaisesRegex(ValueError, "every active hart"):
            verifier.verify(self.args)


if __name__ == "__main__":
    unittest.main()
