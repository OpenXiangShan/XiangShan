#!/usr/bin/env python3
"""按控制器产物汇总正式比较与可区分的交叉读取，保留每个 seed 的未覆盖项。"""
import argparse
import csv
import hashlib
import json
import re
from collections import Counter
from pathlib import Path

from prepare_eda_task_manifest import validate_manifest

LOADS = "lb lh lw ld lbu lhu lwu".split()
SCALAR = set(LOADS + ["fp_" + op for op in LOADS] + "sb sh sw sd".split())
ATOMIC = {op + "_" + width for width in ("w", "d") for op in
          "lr sc amoswap amoadd amoxor amoand amoor amomin amomax amominu amomaxu amocas".split()}
ATOMIC.add("amocas_q")
CBO = set("cbo_zero cbo_clean cbo_flush cbo_inval".split())
VECTOR = {d + "_" + m for d in ("vl", "vs")
          for m in ("unit", "strided", "ordered", "unordered", "whole")} | {"vl_mask", "vs_mask", "vl_fof"}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def read_kv(path):
    return dict(line.split("=", 1) for line in path.read_text().splitlines() if "=" in line)


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def records(log, tag):
    return [dict(re.findall(r"(\w+)=([^\s]+)", line))
            for line in re.findall(r"^UVM_INFO .* \[" + tag + r"\] (.*)$", log, re.M)]


def one(log, tag):
    rows = records(log, tag)
    require(len(rows) == 1, f"{tag} count={len(rows)}")
    return rows[0]


def check_sample(hit, size):
    require(0 <= int(hit["writer"]) < int(hit["reader"]) < size and
            0 <= int(hit["pa"], 16) < 2**48 and
            all(int(hit[k]) >= 0 for k in ("w_epoch", "r_epoch", "position", "offset")) and
            all(int(hit[k], 16) >= 0 for k in ("w_rob", "r_rob")) and
            0 <= int(hit["initial"], 16) <= 255 and
            0 <= int(hit["expected"], 16) <= 255 and
            int(hit["initial"], 16) != int(hit["expected"], 16) == int(hit["actual"], 16),
            "cross witness evidence")


def check_uncache(log, counts, faults):
    raw = one(log, "RM_DUAL_UNCACHE_SUMMARY")
    fields = ("registered published consumed pending nc_load mmio_load nc_store mmio_store "
              "nc_bytes mmio_bytes empty mmio_rejected mmio_written_fault nc_pre_fault "
              "mmio_pre_fault nc_load_fault mmio_load_fault vec_nc_af vec_mmio_af mmio_load_rsp_fault").split()
    c = {key: int(raw[key]) for key in fields}
    require(min(c.values()) >= 0 and c["pending"] == 0 and
            c["registered"] == c["published"] == c["consumed"] == c["nc_store"] + c["mmio_store"],
            "Uncache Store lifecycle")
    stores = {op for op in SCALAR if op.startswith("s")}
    loads = SCALAR - stores
    require(c["consumed"] <= sum(counts[k] for k in stores) and
            c["nc_load"] + c["mmio_load"] <= sum(counts[k] - faults[k] for k in loads) and
            c["nc_load_fault"] + c["mmio_load_fault"] <= sum(faults[k] for k in loads) and
            c["mmio_load_rsp_fault"] <= c["mmio_load_fault"] and
            c["vec_nc_af"] + c["vec_mmio_af"] <= sum(faults[k] for k in VECTOR),
            "Uncache compare totals")
    nc = c["nc_store"] - c["nc_pre_fault"]
    mmio = c["mmio_store"] - c["mmio_pre_fault"] - c["mmio_rejected"]
    pre = c["nc_pre_fault"] + c["mmio_pre_fault"]
    require(c["empty"] == pre + c["mmio_rejected"] and
            pre + c["mmio_written_fault"] <= sum(faults[k] for k in stores) and
            c["mmio_written_fault"] <= mmio and nc <= c["nc_bytes"] <= 8 * nc and
            mmio <= c["mmio_bytes"] <= 8 * mmio, "Uncache Store effects")
    return c


def uncache_gaps(profiles):
    required = {"dual_nc": ("nc_load", "nc_bytes", "vec_nc_af"),
                "dual_io": ("mmio_load", "mmio_bytes", "vec_mmio_af"),
                "dual_io_error": ("mmio_written_fault", "mmio_load_rsp_fault"),
                "dual_pma": ("mmio_load", "mmio_bytes", "vec_mmio_af")}
    return [f"{name}.{key}" for name, profile in profiles.items()
            for key in required.get(name, ()) if not profile["uncache"].get(key)]


def check_special(log, counts, faults):
    raw = one(log, "RM_DUAL_SPECIAL_SUMMARY")
    fields = ("registered published consumed pending atomic_writes atomic_bytes zero_writes "
              "zero_bytes zero_partial sc_ok sc_fail cas_ok cas_fail sc_shadow sc_checked "
              "v2a a2v zero2v").split()
    c = {key: int(raw[key]) for key in fields}
    require(min(c.values()) >= 0 and c["pending"] == 0 and
            c["registered"] == c["published"] == c["consumed"] ==
            sum(counts[k] for k in ATOMIC | CBO), "AMO/CBO lifecycle")
    normal = {op: counts[op] - faults[op] for op in ATOMIC}
    widths = {op: {"w": 4, "d": 8, "q": 16}[op[-1]] for op in ATOMIC}
    rmw = [op for op in ATOMIC if op.startswith("amo") and not op.startswith("amocas")]
    sc = c["sc_ok"] + c["sc_fail"]
    cas = c["cas_ok"] + c["cas_fail"]
    require(sc == normal["sc_w"] + normal["sc_d"] and
            cas == sum(normal[k] for k in ATOMIC if k.startswith("amocas")) and
            c["atomic_writes"] == sum(normal[k] for k in rmw) + c["sc_ok"] + c["cas_ok"],
            "atomic conditional write count")
    fixed = sum(normal[k] * widths[k] for k in rmw)
    conditional = c["atomic_bytes"] - fixed
    # SC、CAS 的成功数按类型汇总，按这场实际出现的宽度计算可写范围。
    def byte_budget(prefix, successes, largest):
        remaining = successes
        total = 0
        for op in sorted((k for k in ATOMIC if k.startswith(prefix)),
                         key=widths.get, reverse=largest):
            n = min(remaining, normal[op])
            total += widths[op] * n
            remaining -= n
        return total

    low, high = (byte_budget("sc_", c["sc_ok"], largest) +
                 byte_budget("amocas_", c["cas_ok"], largest) for largest in (False, True))
    require(conditional % 4 == 0 and low <= conditional <= high and
            c["sc_shadow"] + c["sc_checked"] <= byte_budget("sc_", c["sc_fail"], True),
            "atomic byte count")
    partial = c["zero_partial"]
    full = c["zero_writes"] - partial
    require(0 <= partial <= faults["cbo_zero"] and
            counts["cbo_zero"] - faults["cbo_zero"] <= full and c["zero_writes"] <= counts["cbo_zero"] and
            c["zero_bytes"] % 8 == 0 and
            64 * full + 8 * partial <= c["zero_bytes"] <= 64 * full + 56 * partial, "CBO.ZERO segments")
    require(c["v2a"] <= sum(widths[k] * normal[k] for k in ATOMIC if not k.startswith("sc_")) and
            (not c["v2a"] or any(counts[k] for k in VECTOR if k.startswith("vs_"))) and
            (not c["a2v"] or c["atomic_writes"]) and (not c["zero2v"] or c["zero_writes"]) and
            (not (c["a2v"] or c["zero2v"]) or any(counts[k] for k in VECTOR if k.startswith("vl_"))),
            "AMO/CBO cross evidence")
    return c


def special_gaps(profiles):
    required = {"dual_atomic_cbo": ("atomic_writes", "zero_writes"),
                "dual_lrsc_cas": ("sc_ok", "sc_fail", "cas_ok", "cas_fail", "sc_checked"),
                "dual_zero_uncache": ("zero_partial",)}
    gaps = [f"{name}.{key}" for name, profile in profiles.items()
            for key in required.get(name, ()) if not profile["special"].get(key)]
    for name, profile in profiles.items():
        for group, ops in (("atomic", ATOMIC), ("cbo", CBO)):
            if not any(profile["compared"][k] for k in ops):
                gaps.append(f"{name}.{group}")
            if name == "dual_atomic_fault" and not any(profile["faults"][k] for k in ops):
                gaps.append(f"{name}.{group}_fault")
    for key in ("v2a", "a2v", "zero2v", "sc_shadow"):
        if not any(profile["special"].get(key) for profile in profiles.values()):
            gaps.append(key)
    return gaps


def analyze(log, size, checkpoint):
    for severity in ("ERROR", "FATAL"):
        require(re.findall(r"^UVM_" + severity + r"\s*:\s*(\d+)\s*$", log, re.M) == ["0"]
                and not re.search(r"^UVM_" + severity + r" @", log, re.M), severity)
    require(len(re.findall(r"^-+TEST_PASS-+$", log, re.M)) == 1 and "TEST_FAIL" not in log,
            "incomplete test")
    base = one(log, "RM_DUAL_SUMMARY")
    vec = one(log, "VEC_RM_COMPARE_SUMMARY")
    audit = one(log, "RM_DUAL_AUDIT")
    scalar, vector = int(base["scalar_compared"]), int(base["vector_consumed"])
    total = size + int(checkpoint)
    require(0 < scalar < size and 0 < vector < size and scalar + vector == size, "mixed count")
    require(base["pending"] == "0" and base["cursor"] == f"{total}/{total}" and
            int(audit["commits"]) == total and audit["scalar"] == f"{scalar}/{scalar}" and
            audit["vector"] == f"{vector}/{vector}", "UID audit")
    require(vec["result"] == "PASS_CONFIGURED_SCOPE" and int(vec["checked"]) == vector and
            int(vec["failed"]) == int(vec["incomplete"]) == 0 and
            int(vec["checkpoints"]) == int(checkpoint), "vector audit")
    require(0 <= int(audit["masked"]) <= vector and
            all(0 <= int(audit[k]) <= size for k in ("reentered", "replayed")), "event counters")
    counts, faults = Counter(), Counter()
    for row in records(log, "RM_DUAL_TYPE"):
        op = row["op"]
        require(op in SCALAR | ATOMIC | CBO | VECTOR and op not in counts, f"unexpected/duplicate {op}")
        counts[op], faults[op] = int(row["compared"]), int(row["fault"])
        require(0 <= faults[op] <= counts[op] and counts[op] > 0, op)
    require(sum(counts[k] for k in SCALAR | ATOMIC | CBO) == scalar and
            sum(counts[k] for k in VECTOR) == vector and
            sum(counts[k] for k in VECTOR if k.startswith("vl_")) == int(vec["Load"]) and
            sum(counts[k] for k in VECTOR if k.startswith("vs_")) == int(vec["Store"]) and
            counts["vl_fof"] == int(vec["FOF"]) and
            sum(faults[k] for k in VECTOR) == int(vec["fault"]), "type audit")
    uncache = check_uncache(log, counts, faults)
    special = check_special(log, counts, faults)
    cross = {}
    samples = records(log, "RM_DUAL_WITNESS")
    for row in records(log, "RM_DUAL_CROSS"):
        direction = row.pop("dir")
        require(direction in ("S2V", "V2S") and direction not in cross, "cross direction")
        c = {k: int(v) for k, v in row.items()}
        readers = int(vec["Load"]) if direction == "S2V" else sum(
            counts[k] for k in SCALAR if not k.startswith("s"))
        writers = sum(counts[k] for k in SCALAR if k.startswith("s")) if direction == "S2V" else int(vec["Store"])
        require(min(c.values()) >= 0 and c["distinct"] + c["same"] + c["unknown"] == c["bytes"]
                and c["qualified_loads"] <= min(c["distinct"], c["loads"])
                and (c["qualified_loads"] > 0) == (c["distinct"] > 0)
                and (c["loads"] > 0) == (c["bytes"] > 0)
                and c["loads"] <= min(c["bytes"], readers) and (not c["loads"] or writers > 0),
                "cross accounting")
        hits = [x for x in samples if x["dir"] == direction]
        require(len(hits) == int(c["distinct"] > 0), "cross witness count")
        for hit in hits:
            check_sample(hit, size)
        cross[direction] = c
    require(len(cross) == 2 and all(w["dir"] in cross for w in samples), "cross summary")
    chain = records(log, "RM_DUAL_CHAIN")
    require(audit["chain"] in ("0", "1") and len(chain) == 2 * int(audit["chain"]), "chain count")
    if chain:
        first, second = chain
        for hit in chain:
            check_sample(hit, size)
        require(first["dir"] == "S2V" and second["dir"] == "V2S" and
                all(c["distinct"] for c in cross.values()) and
                first["pa"] == second["pa"] and first["initial"] == second["initial"] and
                int(first["reader"]) < int(second["writer"]) and
                int(first["expected"], 16) != int(second["expected"], 16), "same byte chain")
    return dict(compared=counts, faults=faults, cross=cross, witnesses=samples, chain=chain,
                audit=audit, vector=vec, scalar=base, uncache=uncache, special=special)


def rows(path):
    with path.open() as file:
        records_in_file = list(csv.DictReader(file, delimiter="\t"))
    unique = {row["seed"]: row for row in records_in_file}
    require(len(unique) == len(records_in_file), f"duplicate seed in {path.name}")
    return unique


def summarize(out, plan, controller_rc):
    summary = read_kv(out / "summary.log")
    config = read_kv(out / "config.txt")
    identity = json.loads((out / "run_identity.json").read_text())
    versions = json.loads((plan / "versions.json").read_text())
    require(str(out) == summary["result_dir"] == identity["output_dir"] and
            summary["mode"] == config["mode"] == identity["mode"] and
            summary["run_id"] == config["run_id"], "controller identity")
    require(summary["remote_unknown_jobs"] == summary["record_infra_failure"] ==
            summary["simv_changed"] == "0", "controller state")
    require(config["monitor"] == config["record"] == config["compile"] == "1" and
            config["run_identity_sha256"] == digest(out / "run_identity.json") and
            config["sim_dir"] == identity["sim_dir"] and
            config["shared_path_validation"] == "PASS", "run identity and controller options")
    require(identity["source_manifest_sha256"] == digest(out / "run_source_manifest.json")
            == versions["sources_sha256"] == digest(plan / "sources.json") and
            versions["tasks_sha256"] == digest(plan / "tasks.json"), "plan identity")
    inputs = {row["path"]: row["sha256"] for row in json.loads((plan / "sources.json").read_text())}
    tasks = validate_manifest(plan / "tasks.json")
    require(tasks == json.loads((out / "task_manifest.json").read_text()), "task identity")
    jobs, results = rows(out / "job_tasks.tsv"), rows(out / "results.tsv")
    expected = {str(s): task for task in tasks["tasks"] for s in task["seeds"]}
    require(set(jobs) == set(results) == set(expected) and int(summary["planned"]) == len(jobs),
            "incomplete seed ledger")
    compared, distinct, failures, runs = Counter(), Counter(), {}, {}
    profiles = {task["task_id"]: dict(planned=len(task["seeds"]), audited=0,
                compared=Counter(), faults=Counter(), cross={"S2V": Counter(), "V2S": Counter()},
                events=Counter(), uncache=Counter(), special=Counter()) for task in tasks["tasks"]}
    for seed, task in expected.items():
        row = results[seed]
        require(all(jobs[seed][k] == row[k] == task[k] for k in ("task_id", "tc", "ts", "cfg")),
                f"seed {seed} task identity")
        try:
            require((row["result_state"], row["remote_phase"], row["rc"], row["uvm_count"]) ==
                    ("PASS", "EXIT_CONFIRMED", "0", "0"), row["result_state"] + " " + row["reason"])
            path = out / "status" / f"seed_{seed}.final.log"
            require(Path(row["log"]) == path, "log path")
            log = path.read_text(errors="replace")
            commands = re.findall(r"^Command: (.*)$", log, re.M)
            require(len(commands) == 1, "VCS command")
            cmd = commands[0].split()
            require(Path(cmd[0]) == Path(identity["sim_dir"]) / config["mode"] / "exec/simv" and
                    f"+ntb_random_seed={seed}" in cmd and "+UVM_TESTNAME=basicTest" in cmd and
                    "+VSEQ_MAIN=memblock_dispatch_real_smoke_vseq" in cmd, "test identity")
            folder = out / "tasks" / task["task_id"]
            cfg = task["cfg"] + ".cfg"
            require(digest(folder / "frozen_plus_cfg" / cfg) ==
                    inputs[str(Path(task["plus_file"]) / cfg)], "frozen cfg")
            effective = (folder / "effective_plusargs.txt").read_text().split()
            require(Counter(a for a in cmd if a.startswith("+MEMBLOCK_")) ==
                    Counter(a for a in effective if a.startswith("+MEMBLOCK_")) and
                    all(a in cmd for a in effective) and set(task["plusargs"]) <= set(effective),
                    "effective plusargs")
            args = dict(arg.split("=", 1) for arg in effective if "=" in arg)
            require(len(args) == len(effective), "duplicate effective plusarg")
            info = analyze(log, int(args["+MEMBLOCK_MAIN_TRANS_NUM"]),
                           args.get("+MEMBLOCK_CONTROL_WORKER_TOPOLOGY_MODE") == "1")
            runs[seed] = dict(info, task=task["task_id"], log=str(path),
                              effective_sha256=digest(folder / "effective_plusargs.txt"))
            profile = profiles[task["task_id"]]
            profile["audited"] += 1
            profile["events"].update({k: int(info["audit"][k])
                                      for k in ("masked", "replayed", "reentered", "chain")})
            profile["uncache"].update(info["uncache"])
            profile["special"].update(info["special"])
            profile["compared"].update(info["compared"])
            profile["faults"].update(info["faults"])
            compared.update(info["compared"])
            for direction, values in info["cross"].items():
                profile["cross"][direction].update(values)
                distinct[direction] += values["distinct"]
        except (OSError, KeyError, IndexError, ValueError) as exc:
            failures[seed] = str(exc)
    gaps = sorted((SCALAR | VECTOR) - set(compared))
    gaps += uncache_gaps(profiles)
    special_profiles = {task["task_id"]: profiles[task["task_id"]] for task in tasks["tasks"]
                        if any(re.fullmatch(r"\+MEMBLOCK_OP_CLASS_(AMO|CBO)_WT=[1-9]\d*", arg)
                               for arg in task["plusargs"])}
    if special_profiles:
        gaps += sorted((ATOMIC | CBO) - set(compared))
        gaps += special_gaps(special_profiles)
    gaps += [direction for direction in ("S2V", "V2S") if not distinct[direction]]
    if not any(run["chain"] for run in runs.values()):
        gaps.append("same_byte_chain")
    clean = (controller_rc == 0 and summary["result"] == "PASS" and
             int(summary["pass"]) == int(summary["completed"]) == len(jobs) and not failures)
    status = "PAUSED" if not clean else "COVERAGE_GAPS" if gaps else "TYPE_AND_CROSS_HITS"
    return dict(status=status, versions=versions, run_id=summary["run_id"], controller_rc=controller_rc,
                profiles=profiles, compared=compared, distinct=distinct, gaps=gaps,
                failures=failures, runs=runs)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("plan", type=Path)
    parser.add_argument("out", type=Path)
    parser.add_argument("--controller-rc", type=int, required=True)
    args = parser.parse_args()
    try:
        report = summarize(args.out.resolve(), args.plan.resolve(), args.controller_rc)
    except (OSError, KeyError, ValueError, IndexError) as exc:
        parser.error(str(exc))
    print(json.dumps(report, ensure_ascii=False, indent=2))
    raise SystemExit(0 if report["status"] == "TYPE_AND_CROSS_HITS" else 1)
