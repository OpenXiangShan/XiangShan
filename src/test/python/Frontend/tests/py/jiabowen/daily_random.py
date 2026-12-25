"""Collect the personal seeded DUT roster and export one day's serial run sheet."""

import argparse
import csv
import hashlib
import inspect
import json
import os
import sys
from datetime import date, datetime
from pathlib import Path
from zoneinfo import ZoneInfo

import pytest


HERE = Path(__file__).resolve().parent
FRONTEND = HERE.parents[2]


class Roster:
    def __init__(self):
        self.nodes = []
        self.total = 0
        self.incomplete = []

    def pytest_collection_finish(self, session):
        self.total = len(session.items)
        for item in session.items:
            if any(item.get_closest_marker(m) for m in ("skip", "xfail", "funcov_closure_pending")):
                continue
            if any(condition is True for m in item.iter_markers("skipif")
                   for condition in m.args):
                continue
            # Direct users of the standard RNG are automatic. Helper-based cases
            # can opt in by naming their pytest function test_daily_random_*.
            names = inspect.unwrap(item.obj).__code__.co_names
            if not item.name.startswith("test_daily_random_"):
                if "scenario_rng" not in names:
                    continue
                if "record_scenario" not in names:
                    self.incomplete.append(item.nodeid)
                    continue
            path = item.path.relative_to(FRONTEND).as_posix()
            node = path + "::" + item.nodeid.split("::", 1)[1]
            targets = [
                str(target)
                for marker in ("funcov_tps", "funcov_bins")
                for mark in item.iter_markers(marker)
                for target in mark.args
            ]
            digest = hashlib.sha256(item.path.read_bytes()).hexdigest()
            self.nodes.append((node, digest, " ".join(targets)))


def check_run(root, record, expected_hash):
    """Read a W6 single-node result; a missing scenario cannot establish a daily pass."""
    from env.support.random_regression import derive_seed

    if record["status"] != "PASS":
        return record["status"], ""
    case = root / "case"
    run = json.loads((case / "waveform.run.json").read_text())
    execution = run["execution"]
    node = record["node_id"]
    seed = int(record["seed"])
    junit = record["junit"]
    if (
        junit["tests"] != 1 or junit["errors"] or junit["failures"] or junit["skipped"]
        or record["session_exit"] != 0 or run["outcome"] != "passed"
        or run["checker"]["status"] != "pass" or run["exit_code"] != 0
        or execution["testcase_nodeid"] != node or execution["seed"] != seed
        or execution["testcase_sha256"] != expected_hash
    ):
        return "MISMATCH", ""
    scenarios = [json.loads(line) for line in (case / "waveform.scenarios.jsonl").read_text().splitlines()]
    if not scenarios or scenarios != execution["random_scenarios"]:
        return "SCENARIO_MISMATCH", ""
    fingerprints = []
    for scenario in scenarios:
        key = node + "::" + scenario["scenario_label"]
        params = json.dumps(scenario["parameters"], sort_keys=True, separators=(",", ":"))
        digest = hashlib.sha256(params.encode()).hexdigest()
        if (
            scenario["testcase_nodeid"] != node or scenario["scenario_key"] != key
            or scenario["base_seed"] != seed or scenario["parameters_sha256"] != digest
            or scenario["seed"] != derive_seed(seed, key, ordinal=scenario["ordinal"])
        ):
            return "SCENARIO_MISMATCH", ""
        fingerprints.append(scenario["parameters"].get("payload_sha256") or digest)
    return "PASS", " ".join(fingerprints)


def observed_combinations(node, root):
    """Track stimulus diversity in the two 48-entry IBuffer tests, independent of SV HIT."""
    name = node.split("::")[-1].split("[")[0]
    if name not in {"test_ibuffer_partial_backpressure", "test_ibuffer_exception_boundary"}:
        return None
    flow = json.loads((root / "case/waveform.ibuffer-flow.json").read_text())
    if not flow["completed"] or not flow["trace"]:
        raise ValueError("incomplete IBuffer trace")
    if name == "test_ibuffer_exception_boundary":
        scenario, = [json.loads(line) for line in
                     (root / "case/waveform.scenarios.jsonl").read_text().splitlines()]
        if flow["parameters"] != scenario["parameters"] or flow["seed"] != scenario["seed"]:
            raise ValueError("IBuffer trace does not match the recorded scenario")
        illegal_pcs = set(scenario["parameters"]["illegal_pcs"])
        if not illegal_pcs or len(illegal_pcs) != flow["illegal_inputs"]:
            raise ValueError("incomplete illegal instruction list")
    combinations = set()
    for row in flow["trace"]:
        if name == "test_ibuffer_partial_backpressure":
            held = len(row["visible"])
            if not row["accept"] and 0 < held < 8:
                fire = int(row["valid"] and row["ready"])
                combinations.add(f"held={held}/filled={row['num_out']}/fire={fire}")
        elif (row["fire"] and row["accept"] and row["bypass"] and not row["queued"]
              and not row["first"] and row["moved"] == 8 and len(row["items"]) > 8):
            # A second queued fault has no delivery marker. Classify the
            # input by instruction PC before IBuffer priority selection.
            faults = [i for i, item in enumerate(row["items"]) if item[0] in illegal_pcs]
            if faults in ([7], [8]):
                start = (row["presented"] + row["queued"]) % 48
                wrap = int(start + len(row["items"]) > 48)
                combinations.add(f"bank={start % 4}/position={faults[0]}/wrap={wrap}")
    return combinations


def summarize(output, roots):
    with (output / "plan.csv").open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    plan = {(r["nodeid"], int(r["TB_SEED"])): r for r in rows}
    if not plan or len(plan) != len(rows):
        raise ValueError("empty or duplicate plan")
    versions = set()
    results = {}
    observed = {}
    for root in roots:
        record = json.loads((root / "CHECK_RECORD.json").read_text())
        key = (record["node_id"], int(record["seed"]))
        if key not in plan or key in results:
            raise ValueError(f"unexpected or duplicate node/seed: {root}")
        baseline = record.get("test_baseline_commit") or record["base_head"]
        if not baseline or not record["dut_manifest_sha256"]:
            raise ValueError(f"missing DUT or test identity: {root}")
        versions.add((record["dut_manifest_sha256"], baseline))
        if len(versions) > 1:
            raise ValueError("mixed DUT manifests or test baselines")
        try:
            status, fingerprint = check_run(root, record, plan[key]["testcase_sha256"])
            if status == "PASS":
                observed[key] = observed_combinations(key[0], root)
        except (OSError, KeyError, ValueError, TypeError, IndexError) as error:
            print(f"{root}: {error}", file=sys.stderr)
            status, fingerprint = "INCOMPLETE", ""
        results[key] = (status, fingerprint, str(root.resolve()))
    writer = csv.writer(sys.stdout)
    manifest, baseline = versions.pop()
    writer.writerow(["nodeid", "TB_SEED", "status", "payload_or_parameter_sha256",
                     "run_root", "dut_manifest_sha256", "test_baseline",
                     "observed_count", "new_in_batch", "new_combinations"])
    seen = {}
    for key in plan:
        metrics = ("", "", "")
        combinations = observed.get(key)
        if combinations is not None:
            prior = seen.setdefault(key[0], set())
            new = combinations - prior
            metrics = (len(combinations), len(new), " ".join(sorted(new)))
            prior.update(combinations)
        writer.writerow([*key, *results.get(key, ("NOT_RUN", "", "")), manifest, baseline, *metrics])
    return int(len(results) != len(plan) or any(r[0] != "PASS" for r in results.values()))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--date", type=date.fromisoformat,
                        default=datetime.now(ZoneInfo("Asia/Shanghai")).date())
    parser.add_argument("--rounds", type=int, default=3)
    parser.add_argument("--output", type=Path, required=True, help="Directory for plan.csv and nodes.args")
    parser.add_argument("--results", nargs="+", type=Path, help="Summarize W6 run directories against this plan")
    args = parser.parse_args()
    if not 1 <= args.rounds <= 99:
        parser.error("--rounds must be 1..99")
    output = args.output.resolve()
    sys.path.insert(0, str(FRONTEND))
    if args.results:
        try:
            return summarize(output, args.results)
        except (OSError, ValueError, KeyError, TypeError) as error:
            parser.error(str(error))
    if output.exists():
        parser.error(f"choose a fresh output directory: {output}")

    os.chdir(FRONTEND)
    os.environ.update(TB_ENABLE_DUT_TESTS="1", TB_FRONTEND_SIM="verilator",
                      PYTEST_ADDOPTS="", PYTEST_DISABLE_PLUGIN_AUTOLOAD="1")
    for key in ("TB_PYTEST_EXIT_STATUS_FILE", "TB_FAILURE_LOG"):
        os.environ.pop(key, None)
    roster = Roster()
    result = pytest.main(["-p", "env.runtime.fixtures", "--collect-only",
                          "--frontend-dut-only", "-p", "no:cacheprovider",
                          "-qq", str(HERE)], plugins=[roster])
    if result:
        return int(result)
    if roster.incomplete:
        parser.error(f"missing record_scenario: {roster.incomplete}")
    if not roster.nodes or len({node for node, *_ in roster.nodes}) != len(roster.nodes):
        parser.error("empty or duplicate random DUT roster")

    output.mkdir(parents=True)
    nodes = sorted(roster.nodes)
    (output / "nodes.args").write_text("".join(node + "\n" for node, *_ in nodes), encoding="utf-8")
    seeds = [int(args.date.strftime("%Y%m%d")) * 100 + i for i in range(1, args.rounds + 1)]
    with (output / "plan.csv").open("w", encoding="utf-8", newline="") as stream:
        writer = csv.writer(stream)
        writer.writerow(["date", "TB_SEED", "nodeid", "testcase_sha256", "targets"])
        for seed in seeds:
            for node, digest, targets in nodes:
                writer.writerow([args.date.isoformat(), seed, node, digest, targets])
    print(f"{len(nodes)}/{roster.total} DUT nodes × {len(seeds)} seeds {seeds} -> {output}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
