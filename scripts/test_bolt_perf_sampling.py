#!/usr/bin/env python3
"""Tests for rejecting BOLT instrumentation fallback when PERF is required."""
from __future__ import annotations

import hashlib
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

SCRIPT = Path(__file__).with_name("verify_bolt_perf_sampling.py")


def put(path: Path, payload: bytes) -> str:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(payload)
    return hashlib.sha256(payload).hexdigest()


class PerfSamplingGateTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.training_path = Path(self.temp.name) / "training.json"
        phases = []
        for hart, cpu in ((0, 4), (1, 6)):
            phase = self.training_path.parent / f"hart{hart}"
            put(phase / "perf.data", f"perf{hart}".encode())
            profile = phase / "perf.fdata"
            profile_hash = put(profile, f"profile{hart}".encode())
            phases.append({
                "active_hart": hart,
                "host_cpu": cpu,
                "started": 10 + hart,
                "finished": 30 + hart,
                "method": "sampling",
                "profile": str(profile),
                "profile_sha256": profile_hash,
            })
        self.training = {
            "status": "passed",
            "cores": 2,
            "training_jobs": 2,
            "parallelism_scope": "independent EMU processes; one active guest hart each",
            "phases": phases,
        }
        self.save()

    def save(self) -> None:
        self.training_path.write_text(json.dumps(self.training))

    def run_gate(self) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [sys.executable, str(SCRIPT), "--training", str(self.training_path), "--expected-harts", "2"],
            capture_output=True, text=True, check=False,
        )

    def test_accepts_overlapping_per_hart_perf_sampling(self) -> None:
        result = self.run_gate()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("PASS", result.stdout)

    def test_rejects_instrumentation_fallback_before_bolt(self) -> None:
        self.training["phases"][1]["method"] = "instrumentation"
        self.save()
        result = self.run_gate()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("did not use perf sampling", result.stderr)

    def test_rejects_non_overlapping_hart_runs(self) -> None:
        self.training["phases"][1]["started"] = 31
        self.training["phases"][1]["finished"] = 40
        self.save()
        result = self.run_gate()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("did not overlap", result.stderr)


if __name__ == "__main__":
    unittest.main()
