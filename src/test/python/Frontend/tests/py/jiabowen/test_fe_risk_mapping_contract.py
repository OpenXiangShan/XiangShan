"""Check canonical FE-RISK mappings and keep DUT diagnostics in artifacts."""

from __future__ import annotations

import csv
from pathlib import Path

import pytest

from tests.py.jiabowen.sv_mapping import check_sv_mapping


def _read_rows() -> list[dict[str, str]]:
    path = Path(__file__).resolve().parents[3] / "docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    with path.open(encoding="utf-8-sig", newline="") as handle:
        return list(csv.DictReader(handle))


def test_canonical_sv_references_resolve_to_bound_covergroups():
    mapped = [row for row in _read_rows() if "sv-point:" in row["coverage"]]
    assert mapped
    for row in mapped:
        assert row["TP_ID"], row["coverage"]
        check_sv_mapping(row["coverage"])


def test_fe_risk_active_bins_have_one_actionable_canonical_mapping():
    active = {
        *(f"DEC-IFU-BOUND-{i:03d}" for i in range(1, 13)),
        *(f"DEC-IFU-PRE-{i:03d}" for i in range(1, 4)),
        *(f"DEC-IFU-COMP-{i:03d}" for i in range(1, 10)),
        "NC-TOP-BOUND-004", "NC-TOP-BOUND-002", "NC-IFU-ATTR-002", "NC-IFU-ATTR-005",
        "ATP-PMP-ATTR-016", "ATP-PMP-ATTR-012", "ATP-PMP-ATTR-006", "ATP-PMP-ATTR-013",
    }
    for section, count in (("REQ", 9), ("PREP", 10), ("RET", 5), ("WIN", 9), ("PCHK", 5), ("OUT", 3)):
        active.update(f"CCH-DF-{section}-{i:03d}" for i in range(1, count + 1))
    mapped = [r for r in _read_rows() if r["TP_ID"] in active]
    assert sorted(r["TP_ID"] for r in mapped) == sorted(active)
    for row in mapped:
        assert all(row[column].strip() for column in ("Condition", "Checkpoint", "Object")), row["TP_ID"]
        check_sv_mapping(row["coverage"])


@pytest.mark.parametrize(
    ("label", "tokens"),
    (
        ("cross-page/PBMT/RVI", ("跨页", "PBMT", "RVI")),
        ("second-block ownership", ("第一块", "第二块", "ftqIdx")),
        ("exceptionMask/enqEnable", ("exceptionMask", "enqEnable")),
        ("WayLookup empty/write", ("WayLookup", "empty", "write")),
        ("redirect/trainCache", ("redirect", "trainCache")),
        ("BPU history/replacer", ("history", "replacer")),
    ),
)
def test_fe_risk_terms_are_present_in_canonical_testpoints(label: str, tokens: tuple[str, ...]):
    rows = _read_rows()
    haystack = "\n".join(
        " ".join(str(value or "") for value in row.values()).lower() for row in rows
    )
    missing = [token for token in tokens if token.lower() not in haystack]
    assert not missing, f"{label}: missing canonical test-point token(s): {missing}"


def test_fe_risk_diagnostics_stay_out_of_testpoint_rows():
    """Keep detailed DUT diagnostics in artifacts rather than testpoint rows."""

    assert all(
        not str(row.get("evidence") or "").strip()
        for row in _read_rows()
    )
