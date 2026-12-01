#!/usr/bin/env python3
"""Enforce perf-trigger's native GSIM reset and parallel per-hart BOLT contract."""
from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import sys
from typing import Any


def load(path: Path) -> dict[str, Any]:
    if not path.is_file():
        raise ValueError(f"required GSIM validation evidence is missing: {path}")
    value = json.loads(path.read_text())
    if not isinstance(value, dict):
        raise ValueError(f"expected a JSON object in {path}")
    return value


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest()


def verify(args: argparse.Namespace) -> dict[str, Any]:
    spec = args.spec_dir.expanduser().resolve()
    build = load(spec / "build-validation.json")
    pgo = load(spec / "pgo-validation.json")
    environment = load(spec / "gsim-environment.json")
    training_path = spec / "bolt" / "training.json"
    training = load(training_path)
    emu = spec / "emu-gsim"
    nemu = spec / "riscv64-nemu-interpreter-so"

    if build.get("status") != "static_validated":
        raise ValueError("build-validation.json is not static_validated")
    if build.get("emulator") != "gsim" or build.get("llc") != args.llc:
        raise ValueError("validated emulator/LLC does not match perf-trigger request")
    if build.get("num_cores") != args.num_cores:
        raise ValueError("validated EMU core count does not match perf-trigger request")
    if args.config != "DefaultConfig" or args.num_cores != 2 or args.llc != "ZhuJiang":
        raise ValueError("perf-trigger DefaultConfig contract must be dual-core ZhuJiang")
    config_source = args.xiangshan_dir / "src/main/scala/top/Configs.scala"
    source_text = config_source.read_text()
    start = source_text.find("class DefaultConfig(")
    end = source_text.find("\nclass ", start + 1)
    if start < 0 or end < 0:
        raise ValueError("cannot locate DefaultConfig source definition")
    default_config = source_text[start:end]
    if not all(token in default_config for token in (
        "n: Int = 2", 'LLCConfig("ZhuJiang")', 'ZhuJiangConfig("32MB", ways = 16)'
    )):
        raise ValueError("DefaultConfig source is not dual-core ZhuJiang with 32MB capacity")
    if not emu.is_file() or sha256(emu) != build.get("emu_sha256"):
        raise ValueError("published emu-gsim is missing or differs from validated binary")
    if not nemu.is_file() or build.get("nemu", {}).get("capability") != "multi-core":
        raise ValueError("multi-core NEMU artifact is missing or not validated")

    reset = environment.get("reset_chunk", {})
    printf = environment.get("printf_chunk", {})
    if reset.get("requested") != args.reset_chunk or reset.get("verified") is not True:
        raise ValueError("requested GSIM reset chunk was not probed successfully")
    if printf.get("requested") != args.printf_chunk or printf.get("verified") is not True:
        raise ValueError("requested GSIM printf chunk was not probed successfully")

    if pgo.get("status") != "passed" or pgo.get("method") != "BOLT":
        raise ValueError("BOLT PGO proof did not pass")
    if pgo.get("emu_sha256") != sha256(emu):
        raise ValueError("BOLT proof is not bound to the published emu-gsim")
    if Path(pgo.get("training", "")).resolve() != training_path.resolve():
        raise ValueError("BOLT proof references different per-hart training evidence")
    if sha256(training_path) != pgo.get("training_sha256"):
        raise ValueError("per-hart training evidence differs from the BOLT proof")
    if sorted(pgo.get("active_harts", [])) != list(range(args.num_cores)):
        raise ValueError("BOLT proof does not cover every active hart")
    embedded_pgo = build.get("pgo_validation", {})
    if embedded_pgo.get("status") != "passed" or embedded_pgo.get("method") != "BOLT":
        raise ValueError("build manifest does not embed the passing BOLT proof")
    if embedded_pgo.get("emu_sha256") != pgo.get("emu_sha256"):
        raise ValueError("build and PGO manifests refer to different optimized EMUs")

    if training.get("status") != "passed" or training.get("cores") != args.num_cores:
        raise ValueError("per-hart training did not pass for the requested core count")
    if training.get("requested_training_jobs") != args.training_jobs:
        raise ValueError("training job request does not match perf-trigger policy")
    if training.get("max_cycles_per_hart") != args.max_cycles:
        raise ValueError("BOLT training cycle limit does not match perf-trigger policy")
    binding = training.get("binding", {})
    workload = args.pgo_workload.expanduser().resolve()
    if Path(binding.get("workload", "")).resolve() != workload:
        raise ValueError("per-hart BOLT training used a different workload")
    if not workload.is_file() or sha256(workload) != binding.get("workload_sha256"):
        raise ValueError("per-hart BOLT workload is missing or differs from training proof")
    if training.get("training_jobs") != args.training_jobs:
        raise ValueError("runner did not provide the requested parallel training jobs")
    if training.get("parallelism_scope") != "independent EMU processes; one active guest hart each":
        raise ValueError("training evidence does not prove independent per-hart processes")

    phases = training.get("phases", [])
    if sorted(phase.get("active_hart") for phase in phases) != list(range(args.num_cores)):
        raise ValueError("training evidence is missing one or more hart receipts")
    if len({phase.get("host_cpu") for phase in phases}) != args.training_jobs:
        raise ValueError("per-hart training jobs did not use distinct host CPUs")
    if len(phases) != args.training_jobs:
        raise ValueError("expected one concurrent training receipt per job")
    start = max(float(phase["started"]) for phase in phases)
    finish = min(float(phase["finished"]) for phase in phases)
    if start >= finish:
        raise ValueError("per-hart training receipts show no execution overlap")
    for phase in phases:
        if phase.get("method") != "sampling":
            raise ValueError(
                f"hart {phase.get('active_hart')} did not use Linux perf sampling"
            )
        profile = Path(phase["profile"])
        if not profile.is_file() or sha256(profile) != phase.get("profile_sha256"):
            raise ValueError(f"hart {phase.get('active_hart')} profile is missing or changed")
        perf_data = profile.with_name("perf.data")
        if not perf_data.is_file() or perf_data.stat().st_size == 0:
            raise ValueError(f"hart {phase.get('active_hart')} has no perf.data sample")

    return {
        "status": "PASS",
        "emulator": "gsim",
        "llc": args.llc,
        "num_cores": args.num_cores,
        "config": args.config,
        "zhujiang_capacity": "32MB",
        "reset_chunk": args.reset_chunk,
        "printf_chunk": args.printf_chunk,
        "pgo_method": "BOLT",
        "active_harts": list(range(args.num_cores)),
        "training_jobs": args.training_jobs,
        "training_method": "Linux perf sampling per hart",
        "parallel_training_overlap_seconds": finish - start,
        "pgo_workload": str(workload),
        "pgo_workload_sha256": binding["workload_sha256"],
        "emu_sha256": sha256(emu),
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--spec-dir", type=Path, required=True)
    parser.add_argument("--xiangshan-dir", type=Path, required=True)
    parser.add_argument("--config", required=True)
    parser.add_argument("--num-cores", type=int, choices=(1, 2), required=True)
    parser.add_argument("--llc", choices=("ZhuJiang", "OpenLLC"), required=True)
    parser.add_argument("--reset-chunk", type=int, required=True)
    parser.add_argument("--printf-chunk", type=int, required=True)
    parser.add_argument("--training-jobs", type=int, choices=(1, 2), required=True)
    parser.add_argument("--max-cycles", type=int, required=True)
    parser.add_argument("--pgo-workload", type=Path, required=True)
    args = parser.parse_args()
    args.xiangshan_dir = args.xiangshan_dir.expanduser().resolve()
    try:
        result = verify(args)
    except (OSError, KeyError, TypeError, ValueError, json.JSONDecodeError) as exc:
        print(f"perf-trigger GSIM validation failed: {exc}", file=sys.stderr)
        return 1
    report = args.spec_dir.expanduser().resolve() / "perf-trigger-gsim-validation.json"
    pending = report.with_suffix(".pending")
    pending.write_text(json.dumps(result, indent=2) + "\n")
    pending.replace(report)
    print("PASS: " + json.dumps(result, sort_keys=True))
    print(f"Validation report: {report}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
