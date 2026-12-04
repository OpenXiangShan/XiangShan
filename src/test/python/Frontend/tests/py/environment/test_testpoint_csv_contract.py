from __future__ import annotations

import argparse
import csv
import subprocess
from io import StringIO
from pathlib import Path
from typing import TextIO


def _canonical_testpoint_path() -> Path:
    root = Path(__file__).resolve().parents[3]
    return root / "docs/02_testpoint/Frontend_testpoint_v1.0.csv"


def _check_one_physical_line_per_record(handle: TextIO) -> None:
    reader = csv.DictReader(handle)
    prev_end = 1
    for line, row in enumerate(reader, start=2):
        assert reader.line_num == prev_end + 1, f"row {line} spans multiple physical lines"
        assert all(
            "\n" not in str(value or "") and "\r" not in str(value or "")
            for value in row.values()
        )
        prev_end = reader.line_num


def _check_unique_tp_ids(handle: TextIO) -> None:
    reader = csv.DictReader(handle)
    assert "TP_ID" in (reader.fieldnames or []), "testpoint CSV is missing TP_ID column"
    seen: dict[str, int] = {}
    for row in reader:
        tp_id = str(row.get("TP_ID") or "").strip()
        if not tp_id:
            continue
        assert tp_id not in seen, (
            f"duplicate TP_ID {tp_id!r} at rows {seen[tp_id]} and {reader.line_num}"
        )
        seen[tp_id] = reader.line_num


def _staged_testpoint_contents(testpoint_path: Path) -> StringIO:
    root = Path(__file__).resolve().parents[7]
    result = subprocess.run(
        ["git", "show", f":{testpoint_path.relative_to(root)}"],
        cwd=root,
        check=True,
        stdout=subprocess.PIPE,
    )
    return StringIO(result.stdout.decode("utf-8-sig"), newline="")


def test_canonical_testpoint_csv_uses_one_physical_line_per_record() -> None:
    with _canonical_testpoint_path().open(encoding="utf-8-sig", newline="") as handle:
        _check_one_physical_line_per_record(handle)


def test_canonical_testpoint_csv_has_unique_tp_ids() -> None:
    with _canonical_testpoint_path().open(encoding="utf-8-sig", newline="") as handle:
        _check_unique_tp_ids(handle)


def test_unique_tp_ids_allows_blank_rows_and_numbers_in_different_prefixes() -> None:
    _check_unique_tp_ids(StringIO(
        "name,TP_ID\nheading,\nfirst,ATP-TLB-ADDR-001\n"
        "heading,\nsecond,RST-TOP-BOOT-001\n"
    ))


def test_unique_tp_ids_rejects_duplicates_including_surrounding_whitespace() -> None:
    import pytest

    for duplicate in ("ATP-TLB-ADDR-001", " ATP-TLB-ADDR-001 "):
        with pytest.raises(AssertionError, match="duplicate TP_ID 'ATP-TLB-ADDR-001' at rows 2 and 4"):
            _check_unique_tp_ids(StringIO(
                f"name,TP_ID\nfirst,ATP-TLB-ADDR-001\nheading,\nsecond,{duplicate}\n"
            ))


def test_unique_tp_ids_requires_the_id_column() -> None:
    import pytest

    with pytest.raises(AssertionError, match="missing TP_ID column"):
        _check_unique_tp_ids(StringIO("name\nfirst\n"))


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--staged", action="store_true")
    args = parser.parse_args()
    testpoint_path = _canonical_testpoint_path()

    if args.staged:
        handle = _staged_testpoint_contents(testpoint_path)
    else:
        handle = testpoint_path.open(encoding="utf-8-sig", newline="")
    with handle:
        _check_one_physical_line_per_record(handle)
        handle.seek(0)
        _check_unique_tp_ids(handle)


if __name__ == "__main__":
    main()
