import csv
import json
import re
from functools import cache
from pathlib import Path

import pytest

from env.funcov.registry import default_pilot_csv_path, toffee_bin_id

from env.funcov.py.icache.icache_missunit_funcov import (
    ICACHE_REFILL_ISOLATION_BINS,
    ICACHE_REFILL_ISOLATION_POINT,
)
from tests.py.jiabowen.sv_mapping import check_sv_mapping
from env.funcov.py.ifu.mmio_nc_owner_funcov import (
    MMIO_NC_OWNER_COVERPOINT,
    MMIO_NC_OWNER_SAMPLER_BIN_KEYS,
    MMIO_OWNER_GROUP,
    NC_OWNER_GROUP,
)
from env.funcov.py.ifu.instr_uncache_owner_funcov import (
    INSTR_UNCACHE_OWNER_COVERPOINT,
    INSTR_UNCACHE_OWNER_GROUP,
    INSTR_UNCACHE_OWNER_SAMPLER_BIN_KEYS,
)
from tools.backannotate_funcov import validate_pilot_schema


IFU_FUNCOV_BIN_IDS = {
    *(f"BIN-{index:03d}" for index in range(401, 416)),
    *(f"BIN-{index:03d}" for index in range(424, 433)),
    *(f"BIN-{index:03d}" for index in range(501, 542)),
    "BIN-824",
    *(f"BIN-{index:03d}" for index in range(832, 837)),
    *(f"BIN-{index:03d}" for index in range(889, 899)),
}

ICACHE_PREFETCH_FUNCOV_BIN_IDS = {
    *(f"BIN-{index:03d}" for index in range(650, 674)),
    *(f"BIN-{index:03d}" for index in range(677, 686)),
    *(f"BIN-{index:03d}" for index in range(777, 781)),
}

ICACHE_MISSUNIT_FUNCOV_BIN_IDS = {
    *(f"BIN-{index:03d}" for index in range(686, 717) if index not in (697, 716)),
    *(f"BIN-{index}" for index in range(1005, 1010)),
}

ICACHE_WAYLOOKUP_FUNCOV_BIN_IDS = {
    *(f"BIN-{index:03d}" for index in range(717, 759) if index not in (725, 729, 730)),
    "BIN-1010",
    "BIN-1011",
}

ICACHE_HITMISS_FUNCOV_BIN_IDS = {
    *(f"BIN-{index:03d}" for index in range(759, 769)),
}

IFU_CACHEABLE_PIPELINE_BIN_IDS = {
    *(f"BIN-{index:03d}" for index in range(801, 824)),
    *(f"BIN-{index:03d}" for index in range(825, 832)),
    *(f"BIN-{index:03d}" for index in range(837, 844)),
    *(f"BIN-{index:03d}" for index in range(844, 854)),
    *(f"BIN-{index:03d}" for index in range(854, 889)),
}

ICACHE_MAINPIPE_S2_ECC_BIN_IDS = {
    "BIN-641",
    "BIN-642",
    "BIN-645",
    *(f"BIN-{index:03d}" for index in range(770, 777)),
}

ICACHE_MAINPIPE_ALIGNMENT_BIN_IDS = {
    *(f"BIN-{index}" for index in range(1132, 1140)),
}

ICACHE_MAPPED_STATUSES = {"MODELED", "PARTIAL", "HIT", "BLOCKED"}
MMIO_NC_OWNER_BIN_IDS = {f"BIN-{index}" for index in range(1016, 1094)}
INSTR_UNCACHE_OWNER_BIN_IDS = {f"BIN-{index}" for index in range(1094, 1132)}

IFU_V3_CANONICAL_BLOCK_RANGES = ((595, 770), (1034, 1150), (1192, 1251), (1253, 1357))
IFU_V3_CANONICAL_BLOCK_LEAF_COUNTS = (139, 81, 42, 81)


def test_pilot_maps_unique_bins_to_canonical_testpoints():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )

    summary = validate_pilot_schema(pilot_path)

    assert summary == {"rows": 784, "tp_ids": 578, "mapping_keys": 784}
    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.DictReader(handle))
    assert "Bin_ID" not in rows[0]
    assert len({row["Legacy_Bin_ID"] for row in rows}) == len(rows)
    assert {toffee_bin_id(r): r["Previous_Bin_ID"] for r in rows if r["Previous_Bin_ID"]} == {
        f"BIN-{244 + i}": f"BIN-{201 + i}" for i in range(4)
    }


@cache
def _legacy_bins_by_tp():
    """Join the historical Toffee scope fixtures to testpoints by TP_ID."""
    bins = {}
    with default_pilot_csv_path().open(encoding="utf-8-sig", newline="") as stream:
        for row in csv.DictReader(stream):
            if row["TP_ID"]:
                bins.setdefault(row["TP_ID"], set()).add(toffee_bin_id(row))
    return bins


def _canonical_ifu_blocks(rows):
    scope = json.loads(Path(__file__).with_name("ifu343_scope.json").read_text())
    assert scope["scope_count"] == 343
    assert tuple(scope["section_counts"]) == IFU_V3_CANONICAL_BLOCK_LEAF_COUNTS
    expected = [bid for block in scope["blocks"] for bid in block]
    assert len(expected) == len(set(expected)) == 343
    by_id = {}
    tp_column = rows[0].index("TP_ID")
    for row in rows[1:]:
        ids = _legacy_bins_by_tp().get(row[tp_column], set())
        for bid in ids & set(expected):
            assert ids == {bid}, ("ambiguous canonical mapping", bid)
            assert bid not in by_id, ("duplicate canonical mapping", bid)
            by_id[bid] = row
    assert set(by_id) == set(expected), ("missing canonical bins", set(expected) - set(by_id))
    blocks = [[by_id[bid] for bid in block] for block in scope["blocks"]]
    assert tuple(map(len, blocks)) == IFU_V3_CANONICAL_BLOCK_LEAF_COUNTS
    return blocks


def test_canonical_ifu_references_resolve_to_bound_sv_points():
    path = Path(__file__).resolve().parents[3] / "docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    with path.open(encoding="utf-8-sig", newline="") as stream:
        blocks = _canonical_ifu_blocks(list(csv.reader(stream)))
    for block in blocks:
        for row in block:
            check_sv_mapping(row[8])


def test_mmio_nc_owner_leaves_are_single_bin_and_match_registry():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in MMIO_NC_OWNER_BIN_IDS
        }
    assert set(pilot_rows) == MMIO_NC_OWNER_BIN_IDS
    assert {
        (row["Coverage_Group"], row["Bin_Name"])
        for row in pilot_rows.values()
    } == MMIO_NC_OWNER_SAMPLER_BIN_KEYS
    assert all(
        row["Coverpoint"] == MMIO_NC_OWNER_COVERPOINT
        for row in pilot_rows.values()
    )

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = _legacy_bins_by_tp().get(row["TP_ID"], set()) & MMIO_NC_OWNER_BIN_IDS
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows
            check_sv_mapping(row["coverage"])
            assert row["status"] in {"MODELED", "HIT", "PARTIAL", "BLOCKED"}
            assert row["evidence"] == ""
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == MMIO_NC_OWNER_BIN_IDS
    assert sum(
        row["Coverage_Group"] == MMIO_OWNER_GROUP for row in pilot_rows.values()
    ) == 39
    assert sum(
        row["Coverage_Group"] == NC_OWNER_GROUP for row in pilot_rows.values()
    ) == 39


def test_instr_uncache_owner_leaves_are_complete_and_preserve_sv_models():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in INSTR_UNCACHE_OWNER_BIN_IDS
        }
    assert set(pilot_rows) == INSTR_UNCACHE_OWNER_BIN_IDS
    assert {
        (row["Coverage_Group"], row["Bin_Name"]) for row in pilot_rows.values()
    } == INSTR_UNCACHE_OWNER_SAMPLER_BIN_KEYS
    assert all(
        row["Coverage_Group"] == INSTR_UNCACHE_OWNER_GROUP
        and row["Coverpoint"] == INSTR_UNCACHE_OWNER_COVERPOINT
        for row in pilot_rows.values()
    )

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                _legacy_bins_by_tp().get(row["TP_ID"], set())
                & INSTR_UNCACHE_OWNER_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows
            check_sv_mapping(row["coverage"])
            assert row["status"] in {"MODELED", "PARTIAL", "HIT"}
            assert row["evidence"] == ""
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == INSTR_UNCACHE_OWNER_BIN_IDS


def test_icache_mainpipe_s2_ecc_leaves_are_single_bin_and_match_registry():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )
    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in ICACHE_MAINPIPE_S2_ECC_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_MAINPIPE_S2_ECC_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                _legacy_bins_by_tp().get(row["TP_ID"], set())
                & ICACHE_MAINPIPE_S2_ECC_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows, bin_id
            assert all(
                row[column].strip()
                for column in ("Condition", "Checkpoint", "Object")
            )
            pilot = pilot_rows[bin_id]
            assert row["coverage"] == (
                f"covergroup {pilot['Coverage_Group']}, "
                f"coverpoint {pilot['Coverpoint']}, "
                f"bins {pilot['Bin_Name']} ({bin_id})"
            )
            assert row["status"] in ICACHE_MAPPED_STATUSES
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == ICACHE_MAINPIPE_S2_ECC_BIN_IDS


def test_icache_mainpipe_alignment_leaves_are_single_bin_and_match_registry():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )
    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in ICACHE_MAINPIPE_ALIGNMENT_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_MAINPIPE_ALIGNMENT_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                _legacy_bins_by_tp().get(row["TP_ID"], set())
                & ICACHE_MAINPIPE_ALIGNMENT_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows, bin_id
            assert all(
                row[column].strip()
                for column in ("Condition", "Checkpoint", "Object")
            )
            pilot = pilot_rows[bin_id]
            assert row["coverage"] == (
                f"covergroup {pilot['Coverage_Group']}, "
                f"coverpoint {pilot['Coverpoint']}, "
                f"bins {pilot['Bin_Name']} ({bin_id})"
            )
            assert row["status"] in ICACHE_MAPPED_STATUSES
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == ICACHE_MAINPIPE_ALIGNMENT_BIN_IDS


def test_ifu_predecode_and_two_fetch_leaves_are_single_bin_and_actionable():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {toffee_bin_id(row): row for row in csv.DictReader(handle) if toffee_bin_id(row) in IFU_FUNCOV_BIN_IDS}

    assert set(pilot_rows) == IFU_FUNCOV_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = _legacy_bins_by_tp().get(row["TP_ID"], set()) & IFU_FUNCOV_BIN_IDS
            if not bin_ids:
                continue

            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows, bin_id
            assert all(row[column].strip() for column in ("Condition", "Checkpoint", "Object"))
            assert "构造V3" not in row["Condition"] + row["Checkpoint"]

            check_sv_mapping(row["coverage"])
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == IFU_FUNCOV_BIN_IDS


def test_ifu_cacheable_pipeline_leaves_are_single_bin_and_match_registry():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in IFU_CACHEABLE_PIPELINE_BIN_IDS
        }
    assert set(pilot_rows) == IFU_CACHEABLE_PIPELINE_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                _legacy_bins_by_tp().get(row["TP_ID"], set())
                & IFU_CACHEABLE_PIPELINE_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows, bin_id
            assert all(
                row[column].strip()
                for column in ("Condition", "Checkpoint", "Object")
            )

            check_sv_mapping(row["coverage"])
            assert row["status"] in ICACHE_MAPPED_STATUSES
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == IFU_CACHEABLE_PIPELINE_BIN_IDS


def test_icache_prefetch_leaves_are_single_bin_and_match_registry():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in ICACHE_PREFETCH_FUNCOV_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_PREFETCH_FUNCOV_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                set(re.findall(r"BIN-\d+", row["coverage"]))
                & ICACHE_PREFETCH_FUNCOV_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows, bin_id
            assert all(
                row[column].strip()
                for column in ("Condition", "Checkpoint", "Object")
            )

            pilot = pilot_rows[bin_id]
            expected_coverage = (
                f"covergroup {pilot['Coverage_Group']}, coverpoint {pilot['Coverpoint']}, "
                f"bins {pilot['Bin_Name']} ({bin_id})"
            )
            assert row["coverage"] == expected_coverage
            assert row["status"] in ICACHE_MAPPED_STATUSES
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == ICACHE_PREFETCH_FUNCOV_BIN_IDS


def test_icache_missunit_leaves_are_single_bin_and_match_registry():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in ICACHE_MISSUNIT_FUNCOV_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_MISSUNIT_FUNCOV_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = set(re.findall(r"BIN-\d+", row["coverage"])) & ICACHE_MISSUNIT_FUNCOV_BIN_IDS
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows, bin_id
            assert all(row[column].strip() for column in ("Condition", "Checkpoint", "Object"))
            pilot = pilot_rows[bin_id]
            expected_coverage = (
                f"covergroup {pilot['Coverage_Group']}, coverpoint {pilot['Coverpoint']}, "
                f"bins {pilot['Bin_Name']} ({bin_id})"
            )
            assert row["coverage"] == expected_coverage
            assert row["status"] in ICACHE_MAPPED_STATUSES
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == ICACHE_MISSUNIT_FUNCOV_BIN_IDS


def test_icache_refill_isolation_point_owns_six_distribution_bins():
    group = "icache_missunit_refill"
    root = Path(__file__).resolve().parents[7]
    docs = root / "src/test/python/Frontend/docs"
    with (docs / "03_funcov_model/frontend_bt_functional_coverage_pilot.csv").open(
        encoding="utf-8-sig", newline="",
    ) as handle:
        rows = [row for row in csv.DictReader(handle) if row["Coverage_Group"] == group
                and row["Coverpoint"] == ICACHE_REFILL_ISOLATION_POINT]
    assert len(rows) == 6
    assert {row["Bin_Name"] for row in rows} == set(ICACHE_REFILL_ISOLATION_BINS.values())
    assert len({row["映射测试点路径"] for row in rows}) == 1
    with (docs / "02_testpoint/Frontend_testpoint_v1.0.csv").open(encoding="utf-8-sig", newline="") as handle:
        leaves = [row for row in csv.DictReader(handle) if row["coverage"] == (
            f"covergroup {group}, coverpoint {ICACHE_REFILL_ISOLATION_POINT}"
        )]
    assert len(leaves) == 1


def test_icache_waylookup_leaves_are_single_bin_and_match_registry():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in ICACHE_WAYLOOKUP_FUNCOV_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_WAYLOOKUP_FUNCOV_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = set(re.findall(r"BIN-\d+", row["coverage"])) & ICACHE_WAYLOOKUP_FUNCOV_BIN_IDS
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows, bin_id
            assert all(row[column].strip() for column in ("Condition", "Checkpoint", "Object"))
            pilot = pilot_rows[bin_id]
            expected_coverage = (
                f"covergroup {pilot['Coverage_Group']}, coverpoint {pilot['Coverpoint']}, "
                f"bins {pilot['Bin_Name']} ({bin_id})"
            )
            assert row["coverage"] == expected_coverage
            assert row["status"] in ICACHE_MAPPED_STATUSES
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == ICACHE_WAYLOOKUP_FUNCOV_BIN_IDS


def test_icache_hitmiss_leaves_are_single_bin_and_match_registry():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        pilot_rows = {
            toffee_bin_id(row): row
            for row in csv.DictReader(handle)
            if toffee_bin_id(row) in ICACHE_HITMISS_FUNCOV_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_HITMISS_FUNCOV_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = set(re.findall(r"BIN-\d+", row["coverage"])) & ICACHE_HITMISS_FUNCOV_BIN_IDS
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id, = bin_ids
            assert bin_id not in mapped_rows, bin_id
            assert all(row[column].strip() for column in ("Condition", "Checkpoint", "Object"))
            pilot = pilot_rows[bin_id]
            expected_coverage = (
                f"covergroup {pilot['Coverage_Group']}, coverpoint {pilot['Coverpoint']}, "
                f"bins {pilot['Bin_Name']} ({bin_id})"
            )
            assert row["coverage"] == expected_coverage
            assert row["status"] in ICACHE_MAPPED_STATUSES
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == ICACHE_HITMISS_FUNCOV_BIN_IDS


def test_sv_mapping_rejects_missing_or_invalid_references():
    ref = "sv-point: mmio_fetch_funcov.sv:ifu_uncache_ordering_cg.pbmt_io_wait_cp.pbmt_io_wait_commit"
    check_sv_mapping(ref)
    with pytest.raises(AssertionError):
        check_sv_mapping("BIN-422")
    for token in ("ifu_uncache_ordering_cg", "pbmt_io_wait_cp", "pbmt_io_wait_commit"):
        with pytest.raises(AssertionError):
            check_sv_mapping(ref.replace(token, "unknown"))
