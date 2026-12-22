"""Build a perf_trigger ETA profile (seconds) from completed SPEC26 GSIM logs.

Pass the release's json/checkpoints_all.json, then one or more build result
directories. Redirect stdout to profile/data/<release>.json.
"""

import argparse
import json
from pathlib import Path
import re
import sys


def elapsed_ms(path, image):
    try:
        text = path.read_text(errors="replace")
    except FileNotFoundError:
        return None
    if any(marker not in text for marker in (
        "emu-gsim compiled", "Difftest enabled.", "Warmup finished.",
        "EXCEEDING CYCLE/INSTR LIMIT",
    )):
        return None
    if any(marker in text for marker in ("GOOD TRAP", "BAD TRAP", "ABORT at pc", "FATAL:")):
        return None
    if re.findall(r"^The image is (.+)$", text, re.M) != [str(image)]:
        return None
    retired = re.findall(r"Core-0 instrCnt = ([\d,]+), cycleCnt =", text)
    if len(retired) != 1 or abs(int(retired[0].replace(",", "")) - 40_000_000) > 128:
        return None
    # Some older runner logs wrapped cumulative hours at 24.
    times = re.findall(r"Host time spent:\s*([\d,]+)ms", text)
    if len(times) != 1:
        return None
    return int(times[0].replace(",", ""))


def build_profile(catalog, builds):
    root = catalog.parent.parent / "checkpoint"
    profile = {}
    counts = [0] * len(builds)
    for workload, entry in json.loads(catalog.read_text()).items():
        profile[workload] = {}
        for point, weight in entry["points"].items():
            suffix = f"_{point}_{float(weight):.6f}"
            name = workload + suffix
            image = root / workload / point / f"{suffix}_memory_.zstd"
            samples = []
            for i, build in enumerate(builds):
                ms = elapsed_ms(build / name / "simulator_out.txt", image)
                if ms is not None and ms > 0:
                    samples.append(ms)
                    counts[i] += 1
            if not samples:
                raise ValueError(f"No valid runtime for {name}")
            # Match perf_trigger/profile/profile.py's integer mean in seconds.
            profile[workload][point] = max(1, sum(samples) // (1000 * len(samples)))
    for build, count in zip(builds, counts):
        print(f"{build.name}: {count} samples", file=sys.stderr)
    return profile


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("catalog", type=Path)
    parser.add_argument("builds", nargs="+", type=Path)
    args = parser.parse_args()
    builds = [path.resolve(strict=True) for path in args.builds]
    if len(set(builds)) != len(builds):
        parser.error("Duplicate build directories")
    print(json.dumps(build_profile(args.catalog.resolve(strict=True), builds), indent=2))
