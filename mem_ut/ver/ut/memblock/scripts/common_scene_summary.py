#!/usr/bin/env python3
"""按独立 seed 汇总共用证据，完整窗口只登记已有判据的场景。"""
import argparse
import csv
import json
from collections import Counter
from pathlib import Path

from common_feedback import require


def tally(inputs):
    runs = {}
    rejected = []
    for path in inputs:
        record = json.loads(path.read_text())
        if not record["valid"]:
            rejected.append([str(path), record["reason"]])
            continue
        seed = record["seed"]
        if seed in runs:
            require(runs[seed] == record, "resolve conflicting reports for the same seed first")
        runs[seed] = record
    rows = []
    with Path(__file__).with_name("common_scenes.tsv").open() as stream:
        scenes = list(csv.DictReader(stream, delimiter="\t"))
    require(len({row["scene"] for row in scenes}) == len(scenes) == 40, "scene map")
    for row in scenes:
        scene = row["scene"]
        counts = Counter()
        for record in runs.values():
            if scene == "F3" and record["chain"]:
                for level in "GDWKP":
                    counts[level] += 1
                counts["W_seeds"] += 1
            elif scene == "A4":
                hits = len({tuple(e) for e in record["windows"].get(scene, [])})
                for level in "GDW":
                    counts[level] += hits
                counts["W_seeds"] += int(bool(hits))
            elif scene == "B1":
                hits = {tuple(pair[0]) for pair in record["pairs"] if abs(pair[-1]) > 1}
                counts["G"] += len(hits)
                counts["D"] += len(hits)
            if scene in ("A2", "A3", "A5"):
                counts["candidate"] += len({tuple(item[1:5]) for item in record["raw_candidates"]
                                             if item[0] == scene})
        levels = {level: counts[level] for level in [*"GDWKP", "W_seeds", "candidate"]}
        first = next((level for level in "GDWKP" if counts[level] == 0), "已获下界")
        if scene in ("G4", "H5"):
            first = "G受阻"
        rows.append(dict(**row, **levels, first_missing=first))
    return dict(seeds=sorted(runs), rejected=rejected, scenes=rows)


if __name__ == "__main__":
    cli = argparse.ArgumentParser()
    cli.add_argument("inputs", nargs="+", type=Path)
    cli.add_argument("--output", type=Path, required=True)
    args = cli.parse_args()
    summary = tally(args.inputs)
    args.output.write_text(json.dumps(summary, ensure_ascii=False, indent=2)+"\n")
    if summary["rejected"]:
        raise SystemExit(summary["rejected"])
