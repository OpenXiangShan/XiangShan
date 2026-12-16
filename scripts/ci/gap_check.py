"""Validate a GAP selection before dispatch and the RTL logs behind its report."""

import argparse
import json
import math
from pathlib import Path
import re


NODES = tuple(f"node{i:03d}" for i in (*range(4, 10), *range(20, 29), *range(36, 41)))
SMOKE_POINTS = {"bfs_youtube": "2", "sssp_orkut": "79"}


def server_list(servers):
    # Let perf_trigger probe the whole approved pool, not its random node subset.
    if servers.strip() in ("", "default", "node"):
        return ",".join(NODES)
    names = [s.strip() for s in servers.split(",")]
    if not set(names).issubset(NODES) or len(set(names)) != len(names):
        raise ValueError(f"Expected distinct GAP servers from {','.join(NODES)}")
    return ",".join(names)


def plan(profile, selection):
    data = json.loads(profile.read_text())
    smoke = profile.name == "checkpoints_smoke.json"
    if smoke:
        # Keep the original per-point weights, including partial coverage for Orkut.
        full = json.loads(profile.with_name("checkpoints_all.json").read_text())
        expected = {
            name: {**full[name], "points": {point: full[name]["points"][point]}}
            for name, point in SMOKE_POINTS.items()
        }
        if data != expected:
            raise ValueError("GAP smoke checkpoints do not match the published GAP release")
    elif len(data) != 54 or sum(len(e["points"]) for e in data.values()) != 412:
        raise ValueError("Expected the full GAP release with 54 workloads and 412 checkpoints")

    # Match perf_trigger's prefix semantics. A trailing comma would select everything.
    prefixes = tuple(selection.replace(" ", "").split(",")) if selection else ()
    for prefix in prefixes:
        if not prefix or not any(name.startswith(prefix) for name in data):
            raise ValueError(f"Empty or unknown GAP workload prefix: {prefix!r}")

    checkpoints = []
    for name, entry in data.items():
        if prefixes and not name.startswith(prefixes):
            continue
        ram = entry["guest_ram_gib"]
        if type(ram) is not int or ram not in (4, 8):
            raise ValueError(f"Invalid GAP RAM size for {name}: {ram}")
        points = entry["points"]
        weights = [float(value) for value in points.values()]
        if not all(0 <= w <= 1 for w in weights) or (not smoke and abs(math.fsum(weights) - 1) > 1e-5):
            raise ValueError(f"Invalid GAP coverage for {name}")
        for point, weight in points.items():
            suffix = f"_{point}_{float(weight):.6f}"
            image = profile.parent.parent / "checkpoint" / name / point / f"{suffix}_memory_.zstd"
            if not image.is_file():
                raise FileNotFoundError(image)
            checkpoints.append(name + suffix)
    if not checkpoints or len(set(checkpoints)) != len(checkpoints):
        raise ValueError("Empty or duplicate GAP checkpoint selection")
    return checkpoints


def check_replay(directory):
    stdout = (directory / "simulator_out.txt").read_text(errors="replace")
    stderr = (directory / "simulator_err.txt").read_text(errors="replace")
    log = stdout + "\n" + stderr
    for marker in ("Difftest enabled.", "Warmup finished.", "EXCEEDING CYCLE/INSTR LIMIT"):
        if marker not in log:
            raise ValueError(f"{directory.name}: missing {marker}")
    if any(m in log for m in ("GOOD TRAP", "BAD TRAP", "ABORT at pc", "FATAL:")):
        raise ValueError(f"{directory.name}: unexpected simulator termination")

    def counters(pattern):
        return [int(v.replace(",", "")) for v in re.findall(pattern, log)]

    insts = counters(r"\.rob: commitInstr,\s+([\d,]+)")
    cycles = counters(r"\.rob: clock_cycle,\s+([\d,]+)")
    frontend = counters(r"\.core\.frontend\.inner: numCycles,\s+([\d,]+)")
    retired = counters(r"Core-0 instrCnt = ([\d,]+), cycleCnt =")
    # The shared scorer takes the last ROB counters. Require two complete phases.
    if len(insts) != 2 or len(cycles) != 2 or min(cycles) <= 0 or len(retired) != 1:
        raise ValueError(f"{directory.name}: missing or ambiguous phase counters")
    if frontend and frontend != cycles:
        raise ValueError(f"{directory.name}: frontend and ROB cycles disagree")
    if (
        insts[0] < 20_001_024
        or insts[1] < 20_000_000
        or abs(sum(insts) - 40_001_152) > 64
        or abs(sum(insts) - retired[0]) > 64
    ):
        raise ValueError(f"{directory.name}: invalid GAP replay window {insts}, total {retired[0]}")


def check_report(score, checkpoints):
    matches = re.findall(r"^Checkpoints\s*:\s*(\d+)/(\d+)\s*$", score.read_text(), re.M)
    count = str(len(checkpoints))
    if matches != [(count, count)]:
        raise ValueError(f"Expected {count}/{count} GAP checkpoints, found {matches}")
    for name in checkpoints:
        check_replay(score.parent / name)
    print(f"Verified {count}/{count} GAP checkpoints with DiffTest and both replay phases")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("profile", type=Path)
    parser.add_argument("selection")
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--servers")
    mode.add_argument("--score", type=Path)
    args = parser.parse_args()
    checkpoints = plan(args.profile, args.selection)
    if args.score is None:
        print(server_list(args.servers))
    else:
        check_report(args.score, checkpoints)


if __name__ == "__main__":
    main()
