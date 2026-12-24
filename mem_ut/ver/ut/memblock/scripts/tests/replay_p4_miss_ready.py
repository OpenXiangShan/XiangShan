#!/usr/bin/env python3
"""回放稳定P4日志中的仲裁输入到原版RTL；仅输出诊断，不计整例通过。"""
import argparse
import hashlib
import json
from pathlib import Path
import re
import subprocess
import time


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def extract(log, first, last):
    # 中文注释：先从完整前缀建立各组前态，再展开变化记录；禁止用缺失组冒充空闲。
    state = {}
    updates = {}
    with log.open(errors="strict") as stream:
        for line in stream:
            if "[P4_RESOURCE_CHAIN]" not in line:
                continue
            match = re.search(r"driver_sample=(\d+).*?group=(\S+) payload_rule=", line)
            if not match or int(match[1]) > last:
                continue
            sample, group = int(match[1]), match[2]
            payload = line.split("payload_rule=", 1)[1].split(" ", 1)[1]
            fields = dict(re.findall(r"(\w+)=(\S+)", payload))
            if sample < first:
                state[group] = fields
            else:
                updates.setdefault(sample, {})[group] = fields
    rows = []
    for sample in range(first, last + 1):
        state.update(updates.get(sample, {}))
        missing = [g for g in ["MISS_READY", "MISS_QUEUE"] +
                   [f"ENTRY{i}" for i in range(16)] if g not in state]
        if missing:
            raise ValueError(f"sample {sample}: 缺少前态 {missing}")
        rows.append((sample, {g: dict(v) for g, v in state.items()}))
    return rows


def value(fields, key):
    raw = fields[key]
    if not re.fullmatch(r"[0-9a-fA-F]+", raw):
        raise ValueError(f"{key}: 不可用的四态/缺失数据 {raw}")
    return int(raw, 16)


def make_bench(rtl, rows, out):
    declaration = rtl.read_text().split("module MissReadyGen(", 1)[1].split(");", 1)[0]
    ports = re.findall(r"(input|output)\s+(\[[^\]]+\]\s*)?(\w+)", declaration)
    inputs = [(width.strip(), name) for direction, width, name in ports if direction == "input"]
    ready_names = [f"io_in_{i}_ready" for i in range(4)]
    stimulus = out / "arbiter_inputs.txt"
    with stimulus.open("x") as stream:
        for sample, state in rows:
            f = state["MISS_READY"]
            numbers = [sample] + [value(f, name) for _, name in inputs]
            numbers += [sum(value(f, name) << i for i, name in enumerate(ready_names))]
            stream.write(" ".join(f"{v:x}" for v in numbers) + "\n")
    declarations = "\n".join(f"logic {width} {name};" for _, width, name in ports)
    connections = ",\n".join(f".{name}({name})" for _, _, name in ports)
    args = ", ".join(["sample"] + [name for _, name in inputs] + ["expected"])
    fmt = " ".join(["%h"] * (len(inputs) + 2)) + "\\n"
    actual = "{" + ",".join(reversed(ready_names)) + "}"
    # 中文注释：期望ready只取原日志；附加场景只检验是否服务目标及撤走竞争后能否恢复。
    text = f'''`timescale 1ns/1ps
module p4_miss_ready_replay;
{declarations}
MissReadyGen dut({connections});
integer fd, rc, sample, count, starvation_cycles;
logic [3:0] expected;
string path;
initial begin
  if (!$value$plusargs("STIMULUS=%s", path)) $fatal(1,"missing STIMULUS");
  fd=$fopen(path,"r"); if (!fd) $fatal(1,"cannot read stimulus");
  count=0;
  while (!$feof(fd)) begin
    rc=$fscanf(fd,"{fmt}",{args});
    if (rc=={len(inputs)+2}) begin
      #1;
      if ({actual} !== expected) $fatal(1,"replay mismatch sample=%0d actual=%h expected=%h",sample,{actual},expected);
      count++;
    end else if (rc != -1) $fatal(1,"malformed stimulus rc=%0d",rc);
  end
  $fclose(fd);
  // 有界诊断：目标始终有效；竞争请求同样始终有效，所有query允许接纳。
  io_in_0_valid=1; io_in_1_valid=0; io_in_2_valid=1;
  io_queryMQ_0_ready=1; io_queryMQ_1_ready=1;
  io_queryMQ_2_ready=1; io_queryMQ_3_ready=1;
  starvation_cycles=0;
  repeat(5000) begin
    #1;
    if (io_in_2_ready) $fatal(1,"unexpected target service during sustained port0 contention");
    if (!io_in_0_ready) $fatal(1,"higher priority request did not receive service");
    starvation_cycles++;
  end
  io_in_0_valid=0; #1;
  if (!io_in_2_ready) $fatal(1,"target did not recover after contender withdrawal");
  $display("P4_ARBITER_REPLAY_PASS rows=%0d suppressed=%0d recovery=1 P4_CREDIT=0",count,starvation_cycles);
  $finish;
end
endmodule
'''
    bench = out / "p4_miss_ready_replay.sv"
    bench.write_text(text)
    return bench, stimulus


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--log", required=True, type=Path)
    parser.add_argument("--rtl", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--first", type=int, default=3670319)
    parser.add_argument("--last", type=int, default=3675319)
    ns = parser.parse_args()
    ns.output.mkdir(parents=True, exist_ok=False)
    started = time.monotonic()
    log_sha, rtl_sha = digest(ns.log), digest(ns.rtl)
    rows = extract(ns.log, ns.first, ns.last)
    events = []
    target_valid = full = gated = 0
    for sample, state in rows:
        f = state["MISS_READY"]
        for i in range(3):
            if not value(f, f"io_in_{i}_valid") or value(f, f"io_in_{i}_bits_vaddr") != 0x1ae873e21:
                continue
            target_valid += 1
            occupied = sum(value(state[f"ENTRY{j}"], "req_valid") for j in range(16))
            full += occupied == 16
            if value(f, f"io_queryMQ_{i}_ready"):
                winners = [j for j in range(i) if value(f, f"io_in_{j}_valid") and value(f, f"io_in_{j}_ready")]
                events.append({"sample": sample, "port": i, "occupied": occupied,
                               "target_ready": value(f, f"io_in_{i}_ready"), "winners": winners})
            elif occupied < 16:
                gated += 1
    bench, stimulus = make_bench(ns.rtl, rows, ns.output)
    cmd = ["verilator", "--binary", "--timing", "-Wno-fatal", "--top-module", "p4_miss_ready_replay",
           "--Mdir", str((ns.output/"obj").resolve()), "-j", "2", str(ns.rtl.resolve()), str(bench.resolve())]
    with (ns.output/"compile.log").open("x") as stream:
        subprocess.run(cmd, stdout=stream, stderr=subprocess.STDOUT, check=True)
    run_started = time.monotonic()
    with (ns.output/"run.log").open("x") as stream:
        subprocess.run([str((ns.output/"obj/Vp4_miss_ready_replay").resolve()),
                        f"+STIMULUS={stimulus.resolve()}"], stdout=stream, stderr=subprocess.STDOUT, check=True)
    report = {"result": "LOCAL_ARBITER_REPLAY_PASS_NO_P4_CREDIT", "wave": False,
              "first": ns.first, "last": ns.last, "rows": len(rows), "target_valid": target_valid,
              "full_entries": full, "allocation_gating": gated, "priority_events": events,
              "log_sha256": log_sha, "rtl_sha256": rtl_sha,
              "simulation_seconds": time.monotonic()-run_started,
              "total_seconds": time.monotonic()-started,
              "limits": "仅验证原版仲裁模块对已记录输入的行为；不模拟MissQueue或证明MemBlock整例通过"}
    if digest(ns.log) != log_sha or digest(ns.rtl) != rtl_sha:
        raise RuntimeError("输入在执行期间变化")
    (ns.output/"result.json").write_text(json.dumps(report, indent=2, ensure_ascii=False)+"\n")
    print(json.dumps(report, indent=2, ensure_ascii=False))


if __name__ == "__main__":
    main()
