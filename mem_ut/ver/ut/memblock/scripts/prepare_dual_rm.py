#!/usr/bin/env python3
"""生成双 RM 混合任务、版本及源码清单。只在本地准备输入。"""
import argparse
import hashlib
import json
import os
import re
import subprocess
from pathlib import Path

from prepare_eda_task_manifest import validate_manifest

ROOT = Path(__file__).resolve().parents[1]
REPO = ROOT.parents[3]
CFG = "tc_wave_learning4"
VSEQ = "memblock_dispatch_real_smoke_vseq"

# 同一生产入口。普通 Load/Store 及两种向量方向均参与每个配置。
COMMON = dict(OP_CLASS_INT_LOAD_WT=3, OP_CLASS_FP_LOAD_WT=2, OP_CLASS_STORE_WT=5,
              OP_CLASS_VEC_LOAD_WT=5, OP_CLASS_VEC_STORE_WT=5,
              ADDR_REUSE_EN_1_WT=3, ADDR_REUSE_EN_0_WT=2,
              ADDR_REUSE_LOAD_AFTER_STORE_WT=6, ADDR_REUSE_LOAD_AFTER_LOAD_WT=1,
              ADDR_REUSE_STORE_AFTER_LOAD_WT=2, ADDR_REUSE_STORE_AFTER_STORE_WT=3)
ALL_FORMS = dict(VEC_FORM_NORMAL_WT=1, VEC_FORM_WHOLE_REGISTER_WT=1,
                 VEC_FORM_MASK_LOAD_WT=1, VEC_FORM_FOF_WT=1,
                 VEC_MODE_STRIDED_WT=1, VEC_MODE_INDEXED_UNORDERED_WT=1,
                 VEC_MODE_INDEXED_ORDERED_WT=1)
for field, choices in (("VSEW", ["E8", "E16", "E32", "E64"]),
                       ("VEEW", ["E8", "E16", "E32", "E64"]),
                       ("VLMUL", ["MF8", "MF4", "MF2", "M1", "M2", "M4", "M8"]),
                       ("WHOLE_NF", ["1REG", "2REG", "4REG", "8REG"])):
    for choice in choices:
        ALL_FORMS[f"VEC_{field}_{choice}_WT"] = 1

PROFILES = {
    "dual_reuse": dict(ADDR_REUSE_EN_1_WT=9, ADDR_REUSE_EN_0_WT=1,
                       VEC_VM_UNMASKED_WT=4, VEC_VM_MASKED_WT=1),
    "dual_forms": ALL_FORMS,
    "dual_overlap": dict(ALL_FORMS, VEC_VM_MASKED_WT=5, VEC_MASK_SPARSE_WT=4,
                         ADDR_REUSE_EN_1_WT=8, ADDR_REUSE_STORE_AFTER_STORE_WT=6,
                         VEC_BASE_UNALIGNED_WT=2, VEC_STRIDE_UNALIGNED_WT=1,
                         BOUNDARY_PROFILE_GEN_EN=1, BOUNDARY_MISALIGN_WITHIN_8B_WT=1),
    "dual_fault": dict(ALL_FORMS, L2TLB_S1_PF_1_WT=7, L2TLB_S1_AF_1_WT=3),
    "dual_pressure": dict(ALL_FORMS, ENQ_PER_CYCLE_RAND_EN=1, ENQ_PER_CYCLE_ZERO_WEIGHT=1,
                          ENQ_PER_CYCLE_MIDDLE_WEIGHT=29, ENQ_PER_CYCLE_MAX_WEIGHT=70,
                          L2_RSP_DELAY_MEDIUM_WT=3,
                          L2_RSP_DELAY_LARGE_WT=2, VEC_UOP_SEND_PRI_EN=1),
    "dual_checkpoint": dict(ALL_FORMS, CONTROL_WORKER_TOPOLOGY_MODE=1),
}


# 静态 Sv39 下允许 S1 PBMT 生效。保留普通页以覆盖双向数据依赖。
UNCACHE_BASE = dict(ALL_FORMS, CONTROL_WORKER_TOPOLOGY_MODE=0, MMU_SV39_M_PBMTE_EN=1,
                    PMA_PMP_MODEL_EN=1, PMA_PMP_RAW_COMPARE_EN=1, L2TLB_S1_PTE_MODE=0,
                    L2TLB_S1_PBMT_0_WT=40)
UNCACHE_PROFILES = {
    "dual_nc": dict(UNCACHE_BASE, L2TLB_S1_PBMT_1_WT=60),
    "dual_io": dict(UNCACHE_BASE, L2TLB_S1_PBMT_2_WT=60),
    "dual_io_error": dict(UNCACHE_BASE, L2TLB_S1_PBMT_2_WT=60,
                          UNCACHE_DENIED_WT=25, UNCACHE_CORRUPT_WT=10),
    "dual_pma": dict(UNCACHE_BASE, MAIN_MEM_RANGES_EN=0, L2TLB_S1_PBMT_0_WT=100),
}


# AMO 和 CBO 在每组均可生成。AUTO 组带终局检查点，静态 Sv39 组覆盖 Uncache ZERO。
SPECIAL_BASE = dict(ALL_FORMS, OP_CLASS_AMO_WT=5, OP_CLASS_CBO_WT=4,
                    AMO_FUOP_AMOCAS_W_WT=2, AMO_FUOP_AMOCAS_D_WT=2,
                    AMO_FUOP_AMOCAS_Q_WT=2, PMA_PMP_MODEL_EN=1, PMA_PMP_RAW_COMPARE_EN=1)
SPECIAL_PROFILES = {
    "dual_atomic_cbo": dict(SPECIAL_BASE, CONTROL_WORKER_TOPOLOGY_MODE=1,
                            ADDR_REUSE_EN_1_WT=9, ADDR_REUSE_EN_0_WT=1),
    "dual_lrsc_cas": dict(SPECIAL_BASE, CONTROL_WORKER_TOPOLOGY_MODE=1,
                          AMO_FUOP_LR_W_WT=6, AMO_FUOP_LR_D_WT=6, AMO_CAS_PREFILL_EN_1_WT=60),
    "dual_zero_uncache": dict(SPECIAL_BASE, CONTROL_WORKER_TOPOLOGY_MODE=0,
                               MMU_SV39_M_PBMTE_EN=1, L2TLB_S1_PBMT_0_WT=40,
                               L2TLB_S1_PBMT_1_WT=30, L2TLB_S1_PBMT_2_WT=30,
                               CBO_FUOP_ZERO_WT=8, UNCACHE_DENIED_WT=15),
    "dual_atomic_fault": dict(SPECIAL_BASE, CONTROL_WORKER_TOPOLOGY_MODE=1,
                              AMO_MISALIGN_PERMILLE=100, L2TLB_S1_PF_1_WT=5,
                              L2TLB_S1_AF_1_WT=5, L2_CBO_ACK_DENIED_WT=10),
}


def source_files(rtl):
    paths = {ROOT / "sim/Makefile", REPO.parent / "use_vector_rm.sh",
             REPO.parent / "run_rm_regression.sh", ROOT / f"seq/plus_cfg/{CFG}.cfg"}
    for folder in ("agent", "cfg", "common", "env", "scripts", "seq", "subagent",
                   "subenv", "tb", "tc", "../../common"):
        for path in (ROOT / folder).rglob("*"):
            if path.suffix in {".sv", ".svh", ".v", ".vh", ".f", ".mk", ".sh", ".py", ".c", ".h"}:
                if path.is_file():
                    paths.add(path)
    filelist = rtl / "build/rtl/filelist.f"
    paths.add(filelist)
    for name in filelist.read_text().splitlines():
        if name.strip():
            paths.add(filelist.parent / name.strip())
    return sorted({path.resolve(strict=True) for path in paths})


def revision(directory):
    return subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=directory, text=True).strip()


def prepare(out, per_profile, size, first, profiles=PROFILES):
    rtl = Path(os.environ["MEMBLOCK_RTL_HOME"]).resolve(strict=True)
    declared = set(re.findall(r"MEMBLOCK_PLUS_ARGS_DEFINE\((MEMBLOCK_\w+),",
                              (ROOT / "env/plus.sv").read_text()))
    tasks = []
    for index, (profile, overrides) in enumerate(profiles.items()):
        weights = dict(COMMON, MAIN_TRANS_NUM=size)
        weights.update(overrides)
        start = first + index * per_profile
        args = [f"+MEMBLOCK_{key}={value}" for key, value in weights.items()]
        for key in weights:
            if "MEMBLOCK_" + key not in declared:
                raise ValueError(f"未声明的配置参数 {key}")
        tasks.append(dict(task_id=profile, tc="basicTest", ts=VSEQ, cfg=CFG,
                          plus_file=str(ROOT / "seq/plus_cfg"), plusargs=args,
                          seeds=list(range(start, start + per_profile))))
    out.mkdir(parents=True, exist_ok=False)
    manifest = out / "tasks.json"
    manifest.write_text(json.dumps(dict(schema_version=1, tasks=tasks), indent=2) + "\n")
    validate_manifest(manifest)
    records = [dict(path=str(p), sha256=hashlib.sha256(p.read_bytes()).hexdigest())
               for p in source_files(rtl)]
    (out / "sources.json").write_text(json.dumps(records, indent=2) + "\n")
    version = dict(framework=revision(REPO), rtl=revision(rtl), rtl_path=str(rtl),
                   tasks_sha256=hashlib.sha256(manifest.read_bytes()).hexdigest(),
                   sources_sha256=hashlib.sha256((out / "sources.json").read_bytes()).hexdigest())
    (out / "versions.json").write_text(json.dumps(version, indent=2) + "\n")
    print(f"profiles={len(tasks)} seeds={len(tasks)*per_profile} size={size} sources={len(records)}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("out", type=Path)
    parser.add_argument("--per-profile", type=int, required=True)
    parser.add_argument("--size", type=int, required=True)
    parser.add_argument("--first", type=int, required=True)
    suites = parser.add_mutually_exclusive_group()
    suites.add_argument("--special", action="store_true", help="准备 AMO、CBO 与向量联合任务")
    suites.add_argument("--uncache", action="store_true", help="单独准备 NC、IO 和 PMA 专项")
    args = parser.parse_args()
    profiles = UNCACHE_PROFILES if args.uncache else PROFILES
    if args.special:
        profiles = SPECIAL_PROFILES
    if not 1 <= args.per_profile <= 100000 // len(profiles) or args.size < 2:
        parser.error("请指定有效的每组 seed 数及混合主表规模")
    prepare(args.out, args.per_profile, args.size, args.first, profiles)
