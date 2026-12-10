#!/usr/bin/env python3
"""Audit declared architectural storage (bits) against the two elaborated FIR files.
Requires Python 3 and ripgrep. With no arguments uses the frozen local elaborations.
Only named data structures are counted, prior to optimization and physical mapping.
"""
import argparse
from pathlib import Path
import re
import subprocess

BASE = Path("/nfs/home/lixin/tmp_ci/compound-bop-spec06-gcc16-0.3c-20261125-181526/legacy-dual-bop/build/rtl/SimTop.fir")
COMP = Path("/nfs/home/lixin/tmp_local/compound-bop-second-chance-vbest-rtl-50w100w-20261202/build/rtl/SimTop.fir")
MODULE = re.compile(r"^  (?:public )?(?:ext)?module (\w+) :")
REGISTER = re.compile(r"^    (?:regreset|reg|cmem) (\w+) : (.*?)(?:, clock| @\[|$)")
INSTANCE = re.compile(r"^    inst (\w+) of (\w+)")
WANTED = re.compile(r"(?:Queue4_PrefetchTrain|Queue1_PBestOffsetReq|BankedRecentRequestTable|RecentRequestTable|StudentFilterTable|OffsetScoreTable|TeacherScoreTable|StudentCoverageLearner|[PV]BestOffsetPrefetch|DelayQueue|SharedDelayQueue|PrefetchReqBuffer|CompoundPrefetchBuffer|SRAMTemplate)(?:_\d+)?$")

def inventory(path):
    # First filter by syntax in rg, then by owning module. Module declarations also delimit regions.
    regs, inst = {}, {}
    cmd = ["rg", "--no-filename", "--no-line-number", "^  (public )?(ext)?module |^    (inst|reg|regreset|cmem) ", str(path)]
    with subprocess.Popen(cmd, stdout=subprocess.PIPE, text=True) as process:
        name = None
        for line in process.stdout:
            head = MODULE.match(line)
            if head:
                name = head[1] if WANTED.fullmatch(head[1]) else None
                continue
            if not name:
                continue
            item = REGISTER.match(line)
            child = INSTANCE.match(line)
            if item:
                regs[name, item[1]] = item[2]
            if child:
                inst[name, child[1]] = child[2]
        if process.wait():
            raise RuntimeError(f"cannot scan {path}")
    return regs, inst

def width(fir_type):
    # Count leaves of a ground type or bundle, then multiply by the outer vector length(s).
    # Selected field bundles can nest, but have no internal vectors. Fail closed on a different shape.
    base = fir_type.rstrip()
    n = 1
    while m := re.search(r"\[(\d+)\]$", base):
        n *= int(m[1])
        base = base[:m.start()]
    if "[" in base or re.search(r"\b[SU]Int\b(?!<)", base):
        raise ValueError(f"unexpected FIR type: {fir_type}")
    widths = [int(w) for w in re.findall(r"[SU]Int<(\d+)>", base)]
    assert widths, fir_type
    return sum(widths) * n

def total_regs(regs, modules, fields):
    return sum(width(regs[m, f]) for m in modules for f in fields)

def sram_bits(inst, modules):
    total = 0
    for m in modules:
        arrays = [child for (owner, _), child in inst.items() if owner == m and child.startswith("SRAMTemplate")]
        assert arrays, m
        for wrapper in arrays:
            name = inst[wrapper, "array"]
            shape = re.match(r"sram_array_1p(\d+)x(\d+)", name)
            assert shape, name
            total += int(shape[1]) * int(shape[2])
    return total

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--dual", type=Path, default=BASE)
    parser.add_argument("--compound", type=Path, default=COMP)
    opts = parser.parse_args()
    old, oi = inventory(opts.dual)
    new, ni = inventory(opts.compound)
    o = lambda mods, fs: total_regs(old, mods, fs.split())
    c = lambda mods, fs: total_regs(new, mods, fs.split())
    dual = lambda name: [name, name + "_1"]
    stu = "StudentCoverageLearner"
    new_stu = [stu]
    filt = "StudentFilterTable"
    tq = "Queue4_PrefetchTrain"
    old_buf = ["PrefetchReqBuffer"]
    new_buf = dual("CompoundPrefetchBuffer")
    index_fields = lambda names, n: " ".join(f"{name}_{idx}" for name in names.split() for idx in range(n))
    rows = [
        ("RR 的 tag 与 valid", sram_bits(oi, dual("RecentRequestTable")), sram_bits(ni, ["BankedRecentRequestTable"])),
        ("Student 覆盖位", sram_bits(oi, dual(filt)), sram_bits(ni, [filt])),
        ("覆盖表行 valid", o(dual(filt), "entryValids"), c([filt], "entryValids")),
        ("Teacher 候选分数", o(dual("OffsetScoreTable"), "st"), c(["TeacherScoreTable"], "scores")),
        ("Teacher 轮询、winner 与 phase 控制", o(dual("OffsetScoreTable"), "state prefetchOffset prefetchDisable ptr round bestOffset bestScore phaseBestOffset phaseIssueEnable io_phaseEndPulse_REG"), c(["TeacherScoreTable"], "state phase basePtr completedRounds outstanding bestScore bestPtr domainBestScore domainBestPtr")),
        ("Student 候选池", o(dual(stu), "pool"), c(new_stu, "pool")),
        ("双向边际覆盖计数", 0, c(new_stu, "vMarginal pMarginal")),
        ("样本计数、已选 offset 与域门控", o(dual(stu), "phaseTrainCount selectedOffset selectedValid selectedEnable") + o(["PBestOffsetPrefetch", "VBestOffsetPrefetch"], "issueGate_conf"), c(new_stu, "phaseTrainCount selected issueConf")),
        ("延迟队列数据与管理位", o(dual("DelayQueue"), "queue valids head tail"), c(["SharedDelayQueue"], "entries remaining tail rrPtr studentPtr count rrDoneCount")),
        ("训练队列数据与管理位", o(dual(tq), "ram enq_ptr_value deq_ptr_value maybe_full"), c([tq], "ram enq_ptr_value deq_ptr_value maybe_full")),
        ("请求缓冲项与每项标志", o(old_buf, index_fields("entries valids", 16)) + o(["Queue1_PBestOffsetReq"], "ram maybe_full"), c(new_buf, index_fields("entries valids outstanding lifetime", 8))),
    ]
    print("| 结构 | 原始双 BOP（bit / KiB） | 最终 Compound（bit / KiB） |")
    print("|---|---:|---:|")
    a, b = 0, 0
    for label, old_bits, new_bits in rows:
        print(f"| {label} | {old_bits:,} / {old_bits / 8192:.4f} | {new_bits:,} / {new_bits / 8192:.4f} |")
        a += old_bits
        b += new_bits
    print(f"| **合计** | **{a:,} / {a / 8192:.4f}** | **{b:,} / {b / 8192:.4f}** |")
    print(f"\n减少 {a-b:,} bit，即 {(a-b)/8192:.4f} KiB（{100*(a-b)/a:.2f}%）。")

if __name__ == "__main__":
    main()
