#!/usr/bin/env python3
"""Require independent, overlapping Linux perf samples before native BOLT runs."""
from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import sys
from typing import Any


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest()


def validate(training_path: Path, expected_harts: int) -> dict[str, Any]:
    if expected_harts not in (1, 2):
        raise ValueError("expected harts must be one or two")
    if not training_path.is_file():
        raise ValueError(f"BOLT training evidence is missing: {training_path}")
    training = json.loads(training_path.read_text())
    if not isinstance(training, dict) or training.get("status") != "passed":
        raise ValueError("BOLT per-hart training did not pass")
    if training.get("cores") != expected_harts:
        raise ValueError("BOLT training hart count does not match the requested build")
    if training.get("parallelism_scope") != "independent EMU processes; one active guest hart each":
        raise ValueError("training did not use independent per-hart EMU processes")
    if training.get("training_jobs") != expected_harts:
        raise ValueError("the requested number of parallel training jobs did not run")

    phases = training.get("phases")
    if not isinstance(phases, list) or len(phases) != expected_harts:
        raise ValueError("training evidence does not contain one receipt per hart")
    if sorted(phase.get("active_hart") for phase in phases) != list(range(expected_harts)):
        raise ValueError("training evidence is missing a hart receipt")
    cpus = [phase.get("host_cpu") for phase in phases]
    if any(cpu is None for cpu in cpus) or len(set(cpus)) != expected_harts:
        raise ValueError("hart training jobs did not use distinct host CPUs")

    start = max(float(phase["started"]) for phase in phases)
    finish = min(float(phase["finished"]) for phase in phases)
    if expected_harts > 1 and start >= finish:
        raise ValueError("per-hart PERF training jobs did not overlap")

    for phase in phases:
        hart = phase["active_hart"]
        if phase.get("method") != "sampling":
            raise ValueError(f"hart {hart} did not use perf sampling (instrumentation fallback rejected)")
        profile = Path(phase["profile"])
        if not profile.is_file() or sha256(profile) != phase.get("profile_sha256"):
            raise ValueError(f"hart {hart} PERF profile is missing or changed")
        sample = profile.with_name("perf.data")
        if not sample.is_file() or sample.stat().st_size == 0:
            raise ValueError(f"hart {hart} has no nonempty perf.data sample")

    return {
        "status": "PASS",
        "expected_harts": expected_harts,
        "sampled_harts": list(range(expected_harts)),
        "training_jobs": expected_harts,
        "overlap_seconds": max(0.0, finish - start),
        "sampling_method": "Linux perf record",
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--training", type=Path, required=True)
    parser.add_argument("--expected-harts", type=int, required=True)
    args = parser.parse_args()
    try:
        result = validate(args.training.expanduser().resolve(), args.expected_harts)
    except (OSError, KeyError, TypeError, ValueError, json.JSONDecodeError) as exc:
        print(f"BOLT PERF sampling gate failed: {exc}", file=sys.stderr)
        return 1
    print("PASS: " + json.dumps(result, sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
