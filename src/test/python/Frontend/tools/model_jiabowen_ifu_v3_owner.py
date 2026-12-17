#!/usr/bin/env python3
from __future__ import annotations

import csv
import io
import runpy
from pathlib import Path


_FRONTEND_ROOT = Path(__file__).resolve().parents[1]
_OWNER_MODEL = runpy.run_path(
    str(_FRONTEND_ROOT / "env" / "funcov" / "py" / "ifu" / "owner_v3_funcov.py")
)
OWNER_V3_BIN_SPECS = _OWNER_MODEL["OWNER_V3_BIN_SPECS"]
OWNER_V3_COVERPOINT = _OWNER_MODEL["OWNER_V3_COVERPOINT"]
OWNER_V3_EVENT_TYPE = _OWNER_MODEL["OWNER_V3_EVENT_TYPE"]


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


def _read_csv(path: Path) -> tuple[list[str], list[dict[str, str]]]:
    with path.open(encoding="utf-8-sig", newline="") as handle:
        reader = csv.DictReader(handle)
        return list(reader.fieldnames or []), list(reader)


def _append_pilot_rows(path: Path, fields: list[str], rows: list[dict[str, str]]) -> None:
    buffer = io.StringIO(newline="")
    writer = csv.DictWriter(buffer, fieldnames=fields, lineterminator="\n")
    writer.writerows(rows)
    with path.open("a", encoding="utf-8", newline="") as handle:
        handle.write(buffer.getvalue())


def _mapped_path(rows: list[dict[str, str]], row_index: int) -> str:
    level_fields = ["一级测试点", "二级测试点", "三级测试点", "四级测试点", "五级测试点"]
    headings = [""] * len(level_fields)
    for index in range(row_index + 1):
        row = rows[index]
        for depth, field in enumerate(level_fields):
            value = row[field].strip()
            if not value:
                continue
            headings[depth] = value.replace("@加柏文", "").strip()
            headings[depth + 1 :] = [""] * (len(headings) - depth - 1)
    return "/".join(value for value in headings if value)


def synchronize() -> dict[str, int]:
    _, testpoint_rows = _read_csv(_TESTPOINT_PATH)
    pilot_fields, pilot_rows = _read_csv(_PILOT_PATH)
    # Use the canonical coverage reference to bootstrap missing pilot rows.
    targets = {}
    for index, row in enumerate(testpoint_rows):
        ref = row["coverage"].partition(";")[0].split(" (BIN-")[0].strip()
        if ref and row["TP_ID"]:
            targets.setdefault(ref, []).append(index)
    pilot_by_key = {
        (r["Coverage_Group"], r["Coverpoint"], r["Bin_Name"]): r for r in pilot_rows
    }
    new_pilot_rows: list[dict[str, str]] = []
    for spec in OWNER_V3_BIN_SPECS:
        key = (spec.coverage_group, OWNER_V3_COVERPOINT, spec.bin_name)
        coverage = f"covergroup {key[0]}, coverpoint {key[1]}, bins {key[2]}"
        matches = targets.get(coverage, []) + targets.get("Python point " + ".".join(key), [])
        if len(matches) != 1:
            raise ValueError(f"expected one canonical testpoint for {key}")
        row_index = matches[0]
        row = testpoint_rows[row_index]
        existing = pilot_by_key.get(key)
        if existing is not None:
            if existing["TP_ID"] != row["TP_ID"]:
                raise ValueError(f"pilot TP_ID differs from canonical mapping for {key}")
            continue
        path = _mapped_path(testpoint_rows, row_index)
        pilot_row = {
            "Legacy_Bin_ID": spec.bin_id,
            "TP_ID": row["TP_ID"],
            "阶段": "L1",
            "覆盖类型": "语义事件覆盖",
            "Coverage_Group": spec.coverage_group,
            "Coverpoint": OWNER_V3_COVERPOINT,
            "Bin_Name": spec.bin_name,
            "映射测试点路径": path,
            "建议采样事件": (
                f"Directed checker emits {OWNER_V3_EVENT_TYPE} after evaluating "
                "the leaf condition and checkpoint"
            ),
            "建议观测对象": row["Object"].strip(),
            "命中判据": (
                "condition_met与checkpoint_passed均为true，且observations包含实际观测值"
            ),
            "优先级": "P1",
            "建议试点用例": spec.suggested_testcase,
        }
        new_pilot_rows.append(pilot_row)

    if new_pilot_rows:
        if len(new_pilot_rows) != len(OWNER_V3_BIN_SPECS):
            raise ValueError("owner pilot registry is only partially populated")
        _append_pilot_rows(_PILOT_PATH, pilot_fields, new_pilot_rows)
    return {
        "owner_leaves_modeled": len(OWNER_V3_BIN_SPECS),
        "pilot_rows": len(pilot_rows) + len(new_pilot_rows),
        "first_bin": OWNER_V3_BIN_SPECS[0].bin_id,
        "last_bin": OWNER_V3_BIN_SPECS[-1].bin_id,
    }


if __name__ == "__main__":
    print(synchronize())
