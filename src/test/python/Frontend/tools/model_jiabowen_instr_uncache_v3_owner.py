#!/usr/bin/env python3
from __future__ import annotations

import csv
import io
import subprocess
from pathlib import Path

try:
    from .refresh_jiabowen_ifu_v3_contract import (
        _mapped_paths,
        _read_csv,
        _write_csv,
    )
except ImportError:  # pragma: no cover - direct script compatibility
    from refresh_jiabowen_ifu_v3_contract import _mapped_paths, _read_csv, _write_csv


_FRONTEND_ROOT = Path(__file__).resolve().parents[1]
_TESTPOINT_PATH = (
    _FRONTEND_ROOT
    / "docs"
    / "02_testpoint"
    / "Frontend_testpoint_v1.0.csv"
)
_PILOT_PATH = (
    _FRONTEND_ROOT
    / "docs"
    / "03_funcov_model"
    / "frontend_bt_functional_coverage_pilot.csv"
)
_GROUP = "ifu_instruncache_owner_v3"
_COVERPOINT = "protocol_leaf"
_MODEL_EVIDENCE = "MODEL:sample_instr_uncache_owner_coverage"


def _current_v3_design_baseline() -> str:
    """Resolve the current V3 design baseline from repository merge history."""
    result = subprocess.run(
        [
            "git",
            "log",
            "--first-parent",
            "--merges",
            "--format=%H%x00%P%x00%s",
            "HEAD",
        ],
        cwd=_FRONTEND_ROOT,
        check=True,
        capture_output=True,
        text=True,
    )
    for line in result.stdout.splitlines():
        fields = line.split("\0", 2)
        if len(fields) != 3 or "kunminghu-v3" not in fields[2]:
            continue
        parents = fields[1].split()
        if len(parents) >= 2:
            return parents[1]
    raise RuntimeError("cannot resolve the current kunminghu-v3 design baseline")


_CURRENT_V3_DESIGN_BASELINE = _current_v3_design_baseline()
_OBSOLETE_HALF_STATE_TERMS = (
    "halfPc",
    "halfData",
    "isHalfInstr",
    "prevEndHalfRviData",
    "prevEndHalfRviPc",
)

_LEAVES = (
    "A通道valid保持期间地址addr不变化",
    "A通道valid保持期间memBackTypeMM不变化",
    "A通道valid保持期间memPageTypeNC不变化",
    "A通道fire后进入等待D通道响应",
    "D通道返回后输出data",
    "D通道返回denied时形成取指异常输入",
    "D通道返回corrupt时形成取指异常输入",
    "D通道返回时同步给出needResend判断",
    "等待A握手期间flush取消旧请求",
    "等待D返回期间flush使旧响应不可见",
    "resend过程中flush清理内部resending状态",
    "RVI起始于8B beat末尾2B且不跨页，第一beat clean时触发内部resend",
    "RVI起始于8B beat内0/2/4偏移时不触发内部resend",
    "RVC位于8B beat末尾2B时不触发resend",
    "第一beat corrupt且denied=0时不触发resend而直接异常返回",
    "第一beat corrupt和denied同时返回时不触发resend而直接异常返回",
    "内部resend第二beat请求地址按下一8B beat生成",
    "第二beat clean时拼接前后两个halfword形成完整RVI",
    "第二beat corrupt且denied=0时异常绑定当前RVI",
    "第二beat corrupt和denied同时返回时异常绑定当前RVI",
    "内部resend完成后清理resending状态并只返回一条指令",
    "RVI起始于4K页尾2B且第一半无异常时返回needResend",
    "跨页RVI不假设物理页连续，不能在InstrUncache内部直接取下一页",
    "跨页RVC页尾2B不返回needResend",
    "跨页第一半corrupt=1（denied可为0或1）时不返回needResend",
    "needResend触发IFU uncacheRedirect并原子保存halfRviInfo",
    "IFU保存halfRviInfo后重新发起下一页取指",
    "下一页返回后由IFU侧完成跨页RVI拼接",
    "跨页补半期间flush必须清理IFU halfRviInfo状态与InstrUncache内部状态",
    "RVI第一页低半PMP execute deny时不应继续按第二页数据误译码",
    "RVI第一页低半PMP execute deny时mtval应为RVI起始PC",
    "RVI第一页低半PMP execute deny且第二页可执行时mcause仍为Instruction Access Fault",
    "第一页低半可取、第二页PMP execute deny时mtval仍为RVI起始PC",
    "第一页低半可取、第二页PF/GPF/AF时不把异常PC改成页基址",
    "异常优先级不应把跨页RVI误报成Illegal Instruction",
    "memBackTypeMM正确表达是否主存backing",
    "memPageTypeNC正确表达PBMT.NC属性",
    "MMIO与NC属性混合时由IFU上层决定顺序语义，InstrUncache只执行单次访问与resend语义",
)

_LEGACY_LEAF_ALIASES = {
    "跨页第一半corrupt/denied时不返回needResend": _LEAVES[24],
    "needResend由IFU转化为uncacheRedirect.isHalfInstr": _LEAVES[25],
    "needResend触发IFU uncacheRedirect并保存halfPc/halfData": _LEAVES[25],
    "IFU保存halfPc/halfData后重新发起下一页取指": _LEAVES[26],
    "跨页补半期间flush必须清理IFU half状态与InstrUncache内部状态": _LEAVES[28],
}

_RTL_CONTRACT_REWRITES = {
    _LEAVES[8]: {
        "五级测试点": "A通道等待ready期间WFI撤回valid，解除后以相同请求上下文重发",
        "Condition": "InstrUncache entry处于RefillReq且TL A valid=1、ready=0；随后wfiReq有效，再解除wfiReq",
        "Checkpoint": "wfiReq期间A valid撤回且不发生fire；解除后同一addr/memBackTypeMM/memPageTypeNC重新出现并可握手",
        "Object": "InstrUncache entry state/reqReg、wfiReq、TL A valid/ready/address/user属性及fire",
        "evidence": "RTL_REVIEW:c0ca46459:InstrUncache.io.flush tied false; WFI is the implemented pre-A cancellation mechanism",
    },
    _LEAVES[9]: {
        "五级测试点": "等待D返回期间backend redirect使旧响应不得交付旧IFU路径",
        "Condition": "InstrUncache entry已发TL A并等待D；随后较老backend redirect清理IFU旧事务",
        "Checkpoint": "底层D和InstrUncache response允许自然完成，但旧ftqIdx/PC事务不得进入IBuffer；恢复路径使用新身份",
        "Object": "backend redirect、IFU uncache state/ftqIdx/PC、InstrUncache entry/D/response、IBuffer交付身份",
        "evidence": "RTL_REVIEW:c0ca46459:InstrUncache.io.flush tied false; cancellation is enforced at IFU delivery identity",
    },
    _LEAVES[10]: {
        "五级测试点": "frontend redirect期间内部resend自然完成但旧结果不得交付",
        "Condition": "InstrUncache已因跨8B RVI进入resending，随后backend/checker redirect清理IFU旧事务",
        "Checkpoint": "InstrUncache不接收frontend flush，可自然完成第二beat并清resending；旧路径response不得进入IBuffer，恢复路径身份独立",
        "Object": "redirect、entry resending/state、第二beat TL A/D、InstrUncache response、IFU/IBuffer ftqIdx/PC",
        "evidence": "RTL_REVIEW:c0ca46459:InstrUncache.io.flush tied false; do not require redirect to clear entry state",
    },
    _LEAVES[24]: {
        "五级测试点": _LEAVES[24],
        "Condition": "RVI低半位于4KB页尾2B；第一页TL D返回合法异常组合：corrupt=1且denied为0或1",
        "Checkpoint": "InstrUncache响应保持corrupt/denied且needResend=0；IFU不建立Valid EndHalfRviInfo状态，不把后续独立事务误归因为补半",
        "Object": "第一页TL D corrupt/denied、InstrUncache response、needResend、s0/s1/s2 EndHalfRviInfo",
        "evidence": f"RTL_REVIEW:{_CURRENT_V3_DESIGN_BASELINE}:needResend=crossPageBoundary&&!respCorruptReg&&!isRVC; TileLink denied requires corrupt",
    },
    _LEAVES[25]: {
        "五级测试点": _LEAVES[25],
        "Condition": "跨页RVI第一页clean响应产生needResend，IFU s2事务有效且toIBuffer ready",
        "Checkpoint": "uncacheRedirect.valid由needResend触发并以halfRviInfo原子携带valid/pc/data；随后进入s1_prevEndHalfRviInfo，保留原RVI身份",
        "Object": "needResend、uncacheRedirect.valid/halfRviInfo、s0_prevEndIsHalfRvi、s1/s2_prevEndHalfRviInfo",
        "evidence": f"RTL_REVIEW:{_CURRENT_V3_DESIGN_BASELINE}:#6220 replaces split half-PC/data redirect state with Valid EndHalfRviInfo",
    },
    _LEAVES[28]: {
        "五级测试点": _LEAVES[28],
        "Condition": "IFU已保存第一页halfRviInfo并等待下一页事务；随后backend redirect",
        "Checkpoint": "s0/s1 EndHalfRviInfo存储和s2有效状态被清理，旧half不得拼接或交付到新路径；InstrUncache此时无flush契约",
        "Object": "backend redirect、IFU s0_prevEndIsHalfRvi/s1_prevEndHalfRviInfo/s2_prevEndHalfRviInfo、下一页请求和IBuffer新旧身份",
        "evidence": f"RTL_REVIEW:{_CURRENT_V3_DESIGN_BASELINE}:#6220 keeps half state in IFU Valid EndHalfRviInfo; InstrUncache.io.flush is tied false",
    },
}

_PARTIAL_LEAVES = {
    _LEAVES[31],
    _LEAVES[37],
}
_P0_LEAVES = {
    _LEAVES[22],
    *_PARTIAL_LEAVES,
}


def current_v3_contract_snapshot() -> dict[str, object]:
    """Validate that future synchronization emits only the current V3 half state.

    Legacy names remain accepted as input aliases so an old row can be located,
    but they must never be emitted into the refreshed CSV/pilot contract.
    """
    emitted = [*_LEAVES]
    for rewrite in _RTL_CONTRACT_REWRITES.values():
        emitted.extend(str(value) for value in rewrite.values())
    stale = sorted(
        {
            term
            for term in _OBSOLETE_HALF_STATE_TERMS
            if any(term in text for text in emitted)
        }
    )
    if stale:
        raise ValueError(
            "current V3 InstrUncache model emits obsolete half-state terms: "
            + ", ".join(stale)
        )
    required = ("halfRviInfo", "EndHalfRviInfo")
    missing = [term for term in required if not any(term in text for text in emitted)]
    if missing:
        raise ValueError(
            "current V3 InstrUncache model lacks atomic half-state terms: "
            + ", ".join(missing)
        )
    return {
        "design_baseline": _CURRENT_V3_DESIGN_BASELINE,
        "half_state_contract": "Valid EndHalfRviInfo / halfRviInfo",
        "legacy_aliases_input_only": True,
    }


def _append_pilot_rows(fields: list[str], rows: list[dict[str, str]]) -> None:
    buffer = io.StringIO(newline="")
    writer = csv.DictWriter(buffer, fieldnames=fields, lineterminator="\n")
    writer.writerows(rows)
    with _PILOT_PATH.open("a", encoding="utf-8", newline="") as handle:
        handle.write(buffer.getvalue())


def synchronize() -> dict[str, int]:
    # Fail closed before any CSV write if a future edit reintroduces old V3
    # split-half semantics.
    current_v3_contract_snapshot()
    testpoint_fields, testpoint_rows = _read_csv(_TESTPOINT_PATH)
    pilot_fields, pilot_rows = _read_csv(_PILOT_PATH)
    registered = [r for r in pilot_rows if r["Coverage_Group"] == _GROUP]
    if registered:
        # Reviewed leaves may be renamed. Never replay the bootstrap rewrites on them.
        targets = {r["TP_ID"]: r["coverage"] for r in testpoint_rows if r["TP_ID"]}
        expected = {f"instruncache_leaf_{i:03d}" for i in range(1, len(_LEAVES) + 1)}
        if len(registered) != len(expected) or {r["Bin_Name"] for r in registered} != expected:
            raise ValueError("InstrUncache pilot registry is incomplete or duplicated")
        for r in registered:
            ref = f"covergroup {_GROUP}, coverpoint {_COVERPOINT}, bins {r['Bin_Name']}"
            actual = targets.get(r["TP_ID"], "").partition(";")[0].split(" (BIN-")[0]
            if r["Coverpoint"] != _COVERPOINT or actual not in {
                ref, f"Python point {_GROUP}.{r['Bin_Name']}", f"Python point {_GROUP}.{_COVERPOINT}.{r['Bin_Name']}"
            }:
                raise ValueError(f"InstrUncache mapping mismatch for {r['TP_ID']}")
        return {"registered_leaves": len(registered), "new_pilot_rows": 0, "first_bin": 1094, "last_bin": 1131}

    row_by_leaf: dict[str, int] = {}
    for index, row in enumerate(testpoint_rows):
        leaf = _LEGACY_LEAF_ALIASES.get(
            row["五级测试点"].strip(), row["五级测试点"].strip()
        )
        if leaf in _LEAVES:
            if leaf in row_by_leaf:
                raise ValueError(f"duplicate InstrUncache leaf: {leaf}")
            row_by_leaf[leaf] = index
    missing = set(_LEAVES) - set(row_by_leaf)
    if missing:
        # The tool is idempotent after the reviewed flush leaves are renamed.
        rewritten = {
            values["五级测试点"]: original
            for original, values in _RTL_CONTRACT_REWRITES.items()
            if "五级测试点" in values
        }
        for index, row in enumerate(testpoint_rows):
            original = rewritten.get(row["五级测试点"].strip())
            if original is not None:
                row_by_leaf[original] = index
        missing = set(_LEAVES) - set(row_by_leaf)
    if missing:
        raise ValueError(f"missing InstrUncache leaves: {sorted(missing)}")

    new_pilot_rows: list[dict[str, str]] = []
    for ordinal, leaf in enumerate(_LEAVES, start=1):
        row_index = row_by_leaf[leaf]
        row = testpoint_rows[row_index]
        tp_id = row["TP_ID"]
        bin_name = f"instruncache_leaf_{ordinal:03d}"
        python_mapping = (
            f"covergroup {_GROUP}, coverpoint {_COVERPOINT}, bins {bin_name}"
        )
        if bin_name not in row["coverage"]:
            row["coverage"] = "; ".join(
                part for part in (row["coverage"].strip(), python_mapping) if part
            )
        if row["status"] == "UNMAPPED":
            row["status"] = "MODELED"
        if leaf in _PARTIAL_LEAVES and row["status"] != "HIT":
            row["status"] = "PARTIAL"
        if _MODEL_EVIDENCE not in row["evidence"]:
            row["evidence"] = "; ".join(
                part for part in (_MODEL_EVIDENCE, row["evidence"].strip()) if part
            )
        rewrite = _RTL_CONTRACT_REWRITES.get(leaf)
        if rewrite:
            for field, value in rewrite.items():
                if field == "evidence":
                    if value not in row[field]:
                        row[field] = "; ".join(
                            part for part in (value, row[field].strip()) if part
                        )
                else:
                    row[field] = value

        paths = _mapped_paths(testpoint_rows)
        pilot_row = {
            "Legacy_Bin_ID": f"BIN-{1093 + ordinal}",
            "TP_ID": tp_id,
            "阶段": "L1",
            "覆盖类型": "协议叶子覆盖",
            "Coverage_Group": _GROUP,
            "Coverpoint": _COVERPOINT,
            "Bin_Name": bin_name,
            "映射测试点路径": paths[row_index],
            "建议采样事件": row["Condition"].strip(),
            "建议观测对象": row["Object"].strip(),
            "命中判据": row["Checkpoint"].strip(),
            "优先级": "P0" if leaf in _P0_LEAVES else "P1",
            "建议试点用例": "fe_instr_uncache_protocol_v3",
        }
        new_pilot_rows.append(pilot_row)

    _write_csv(_TESTPOINT_PATH, testpoint_fields, testpoint_rows)
    _append_pilot_rows(pilot_fields, new_pilot_rows)
    return {
        "registered_leaves": len(_LEAVES),
        "new_pilot_rows": len(new_pilot_rows),
        "first_bin": 1094,
        "last_bin": 1131,
    }


if __name__ == "__main__":
    print(synchronize())
