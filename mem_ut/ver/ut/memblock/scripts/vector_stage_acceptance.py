#!/usr/bin/env python3
"""从归档原始日志和事件重建第二次冻结的核对结果。"""
from collections import Counter
from pathlib import Path
import argparse
import csv
import hashlib
import json
import re

from common_feedback import require
from summarize_dual_rm import analyze, read_kv, SCALAR, VECTOR
from vector_element_feedback import KINDS, report


def controller(run):
    control = read_kv(run/"summary.log")
    params = read_kv(run/"config.txt")
    require(control["result"] == "PASS" and control["planned"] == control["pass"]
            and all(control[key] == "0" for key in ("infra","incomplete","aborted","pending",
                                                    "remote_unknown_jobs","not_run","fail","simv_changed")),
            "controller "+str(run))
    for key, value in dict(monitor="1", record="1", wave="0", verbosity="UVM_NONE",
                           error_limit="1", timeout_ns="100000000").items():
        require(params[key] == value, key)
    with (run/"results.tsv").open() as stream:
        jobs = list(csv.DictReader(stream, delimiter="\t"))
    require(len(jobs) == len(set(row["seed"] for row in jobs)) == int(control["planned"]), "job count")
    for row in jobs:
        require((row["result_state"],row["remote_phase"],row["rc"],row["uvm_count"])
                == ("PASS","EXIT_CONFIRMED","0","0"), "seed "+row["seed"])
    return jobs


def normalize(path):
    for line in path.open():
        a = line.split()
        if a[0] == "V":
            yield a
        elif a[0] == "END":
            yield [a[0],a[-1]]
        elif a[5] not in KINDS and a[5] not in ("VPORT","VSTD","VFAULT"):
            yield a[1:]


def compare_traces(root):
    counts = {}
    for seed in (16221201,16221202):
        name = f"common_{seed}.events"
        active = list(normalize(root/"evidence/verify01"/name))
        baseline = list(normalize(root/"evidence/observe_off01"/name))
        require(active == baseline, "common observation interference")
        require((root/"evidence/observe_off01"/name).read_bytes() ==
                (root/"evidence/baseline"/name).read_bytes(), "baseline event mismatch")
        counts[seed] = len(active)-2
    return counts


def build_inputs(run):
    identity = json.loads((run/"run_identity.json").read_text())
    raw = (run/"run_source_manifest.json").read_bytes()
    require(hashlib.sha256(raw).hexdigest() == identity["source_manifest_sha256"], "input manifest digest")
    prefix = Path(identity["output_dir"]).parent
    inputs = {str(Path(t["path"]).relative_to(prefix)):t["sha256"] for t in json.loads(raw)}
    require(len(inputs) == len(json.loads(raw)) == 2670, "compile input count")
    return identity["simv_sha256"], inputs


def comparison(root):
    def plan(run):
        tasks = json.loads((run/"task_manifest.json").read_text())["tasks"]
        for t in tasks:
            require(t.pop("plus_file").endswith("/mem_ut/ver/ut/memblock/seq/plus_cfg"), "cfg path")
        return tasks

    def selected(log):
        # 源码插入会改变 UVM 行号，保留仿真时间、组件、记录顺序和全部字段。
        return [re.sub(r"\(\d+\) :", " :", line) for line in log.splitlines()
                if line.startswith("$finish at simulation time") or
                re.match(r"UVM_INFO .*\[(RM_DUAL_|VEC_RM_COMPARE_SUMMARY)", line)]

    baseline = root/"evidence/history"
    final_sha, final_inputs = build_inputs(root/"verify01")
    old_sha, old_inputs = build_inputs(root/"history03")
    changed = "XiangShan/mem_ut/ver/ut/memblock/tb/common_observer.svh"
    require(set(old_inputs) == set(final_inputs) and
            [p for p in final_inputs if final_inputs[p] != old_inputs[p]] == [changed], "m03 delta")
    for path, digest in [(root/changed, final_inputs[changed]),
                         (baseline/"common_observer.m03.svh", old_inputs[changed])]:
        require(hashlib.sha256(path.read_bytes()).hexdigest() == digest, "observer digest")
    result = dict(final_simv=final_sha, m03_simv=old_sha, changed_input=changed, seeds={})
    for first, second, size in [("recheck01","history03",3), ("cal01","observe_off01",2),
                                ("smoke01","compat01",3)]:
        base, run = baseline/first, root/second
        jobs = controller(run)
        require(len(jobs) == size and plan(base) == plan(run), "baseline task selection")
        require((base/"effective_plusargs.txt").read_bytes() == (run/"effective_plusargs.txt").read_bytes()
                and "+vec_element_trace=1" not in (run/"effective_plusargs.txt").read_text(), "plusargs")
        expected = {str(s) for task in plan(base) for s in task["seeds"]}
        require(expected == {row["seed"] for row in jobs}, "baseline seeds")
        for row in jobs:
            seed = row["seed"]
            rel = "status/seed_"+seed+".final.log"
            ref, log = (p/rel for p in (base,run))
            a, b = ref.read_text(), log.read_text()
            lines = selected(b)
            require(lines == selected(a) and len([s for s in lines if s.startswith("$finish")]) == 1,
                    "baseline summary or time "+seed)
            data = dict(run=second, finish=lines[-1].split()[-1], rm_lines=len(lines)-1)
            if second != "compat01":
                size_main = int(re.search(r"\+MEMBLOCK_MAIN_TRANS_NUM=(\d+)\b",b)[1])
                rm = analyze(b, size_main, False)
                data.update(main=size_main, vector=int(rm["scalar"]["vector_consumed"]),
                            scalar=int(rm["scalar"]["scalar_compared"]))
            if seed == "16221204":
                warnings = [s for s in b.splitlines() if s.startswith("UVM_WARNING @")]
                require(len(warnings) == 187 and warnings == [s for s in a.splitlines()
                        if s.startswith("UVM_WARNING @")], "scalar warning mismatch")
                events = "common_16221204.events"
                raw = (root/"evidence/compat01"/events).read_bytes()
                require(raw == (root/"evidence/baseline"/events).read_bytes(), "scalar events")
                data.update(warnings=len(warnings), identical_events_sha256=hashlib.sha256(raw).hexdigest())
            result["seeds"][seed] = data
    return result


def audit(root, full):
    total = Counter()
    details = {}
    binary = set()
    runs = ["verify01","mixed01"]
    if full:
        runs.extend(["observe_off01","compat01"])
    for name in runs:
        run = root/name
        jobs = controller(run)
        sha, inputs = build_inputs(run)
        if name == "verify01":
            reference = inputs
        require(inputs == reference, "final inputs")
        binary.add(sha)
        if name not in ("verify01","mixed01"):
            continue
        for row in jobs:
            seed = row["seed"]
            require(seed not in details, "duplicate seed")
            log = run/"status"/f"seed_{seed}.final.log"
            ev = root/"evidence"/name/f"common_{seed}.events"
            result = report(ev,log)
            empty = seed in ("16221304","16221305")
            require(result["result"] == ("NO_SAMPLE" if empty else "CHECKED"),
                    f"{seed} {result.get('reason',result.get('problems'))}")
            c = result["counts"]
            require(all(c[k+"_equal"] == c[k+"_required"] for k in ("load","store")), "byte accounting")
            text = log.read_text()
            count = int(re.search(r"\+MEMBLOCK_MAIN_TRANS_NUM=(\d+)\b",text)[1])
            rm = analyze(text, count, False)
            if seed == "16221316":
                require(set(rm["compared"]) == SCALAR | VECTOR, "joint type coverage")
            result["main"] = count
            result["dual_compared"] = rm["compared"]
            total.update(c)
            total["main"] += count
            details[seed] = result
    require(len(binary)==1 and len(details)==18, "binary identity or sample count")
    require(total["fof_fault_position"] == total["fof_element_zero"]+total["fof_equal"]+
            total["fof_interval_only"] and total["fof_equal"] and total["split_retry"] and
            total["load_discrete_complete"] and total["store_fifo_INCREASING"] and
            total["replayed_store_with_std"], "targeted scenarios")
    require(all(total["vsm_vl_"+str(i)] for i in (0,1,7,8,9,15,16,17)), "mask lengths")
    return dict(simv_sha256=binary.pop(), totals=total, runs=details,
                baseline_comparison=comparison(root) if full else None,
                unchanged_events=compare_traces(root) if full else None)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root",type=Path)
    parser.add_argument("--targeted-only",action="store_true")
    parser.add_argument("--output",type=Path,required=True)
    args = parser.parse_args()
    summary = audit(args.root,not args.targeted_only)
    args.output.write_text(json.dumps(summary,indent=2,ensure_ascii=False)+"\n")
    print(len(summary["runs"]), "runs", summary["totals"]["main"],"instructions",
          summary["totals"]["macros"], "vectors", summary["unchanged_events"])
