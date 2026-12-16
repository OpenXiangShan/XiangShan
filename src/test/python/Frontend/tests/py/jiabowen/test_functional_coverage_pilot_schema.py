import ast
import csv
import json
import re
import subprocess
from pathlib import Path

import pytest

from env.funcov.py.icache.icache_missunit_funcov import (
    ICACHE_REFILL_ISOLATION_BINS,
    ICACHE_REFILL_ISOLATION_POINT,
)
from env.funcov.py.ifu import cacheable_pipeline_funcov, compact_funcov
from env.funcov.py.ifu import instr_uncache_owner_funcov as instr_uncache_sampler
from env.funcov.py.ifu import mmio_nc_owner_funcov as mmio_nc_owner_sampler
from env.funcov.py.ifu.owner_v3_funcov import (
    OWNER_V3_BIN_SPECS,
    OWNER_V3_BLOCKED_BIN_IDS,
    OWNER_V3_SOURCE_RULES,
)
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
from tools import model_jiabowen_instr_uncache_v3_owner as instr_uncache_model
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

IFU_V3_OWNER_MARKER_BLOCK_LEAF_COUNTS = (139, 43, 42, 81)
IFU_V3_PENDING_CACHEABLE_TP_ID = "CCH-IFU-S1IN-017"
IFU_V3_CANONICAL_BLOCK_RANGES = ((595, 770), (1034, 1150), (1192, 1251), (1253, 1357))
IFU_V3_CANONICAL_BLOCK_LEAF_COUNTS = (139, 81, 42, 81)
IFU_V3_OBSOLETE_6220_CONTRACT = re.compile(
    r"selectBlock|halfPc|halfData|halfInstr|isHalfInstr|prevEndHalfRviData|"
    r"s1_totalInstrRange|s1_prevIBufEnqPtr(?!Dup)|s2_alignInstrData|"
    r"s2_realAlignInstrData|s2_alignPc|s2_alignInstrValid|"
    r"s2_prevEndHalfRviData|s2_prevEndHalfPc|secondRange|"
    r"wbAlignInstrEndOffset|io_toIfu_req_bits_[01]_"
)
IFU_V3_FORBIDDEN_OWNER_TERMS = {
    "ifu_instr_boundary_v2",
    "targetFault",
    "target fault",
    "s3_valid",
    "s3_icacheMeta",
    "s3_reqIsUncache",
    "prevLast",
    "lastInstrIsHalfRvi",
    "fixedTwoFetchRange",
    "firstPredTakenIdx",
    "f3/s3",
    "s3 payload",
}
MODELED_RUNTIME_PRODUCER_GAP_BIN_IDS = frozenset(
    {
        "BIN-901",
        "BIN-909",
        "BIN-951",
        "BIN-952",
        "BIN-955",
        "BIN-956",
        "BIN-979",
        "BIN-984",
        "BIN-987",
        "BIN-1004",
    }
)

_BIN_ID_PATTERN = re.compile(r"BIN-\d+")
_COVERGROUP_MAPPING_PATTERN = re.compile(
    r"covergroup\s+([^,;]+?)\s*,\s*coverpoint\s+([^,;]+?)\s*,\s*bins\s+([^;()\s]+)"
)
_PYTHON_POINT_MAPPING_PATTERN = re.compile(
    r"Python point\s+([A-Za-z0-9_]+)\.([A-Za-z0-9_]+)\.([A-Za-z0-9_]+)"
)
_PYTHON_SHORT_POINT_PATTERN = re.compile(
    r"Python point\s+([A-Za-z0-9_]+)\.([A-Za-z0-9_]+)\s*(?:;|$)"
)


def _load_pilot_rows(pilot_path):
    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        return {row["Bin_ID"].strip(): row for row in csv.DictReader(handle)}


def _pilot_mapping_indexes(pilot_by_id):
    exact = {}
    group_bin = {}
    for bin_id, row in pilot_by_id.items():
        triple = (
            row["Coverage_Group"].strip(),
            row["Coverpoint"].strip(),
            row["Bin_Name"].strip(),
        )
        exact[triple] = bin_id
        group_bin[(triple[0], triple[2])] = bin_id
    return exact, group_bin


def _coverage_bin_ids(coverage, pilot_by_id, exact_index, group_bin_index):
    """Resolve both legacy BIN annotations and migrated SV-era coverage strings."""
    found = set(_BIN_ID_PATTERN.findall(coverage))
    for match in _COVERGROUP_MAPPING_PATTERN.finditer(coverage):
        triple = tuple(part.strip() for part in match.groups())
        bin_id = exact_index.get(triple)
        if bin_id in pilot_by_id:
            found.add(bin_id)
    for match in _PYTHON_POINT_MAPPING_PATTERN.finditer(coverage):
        triple = tuple(part.strip() for part in match.groups())
        bin_id = exact_index.get(triple)
        if bin_id in pilot_by_id:
            found.add(bin_id)
    for match in _PYTHON_SHORT_POINT_PATTERN.finditer(coverage):
        bin_id = group_bin_index.get(
            (match.group(1).strip(), match.group(2).strip())
        )
        if bin_id in pilot_by_id:
            found.add(bin_id)
    return found


def _coverage_matches_pilot_mapping(coverage, pilot_row, bin_id):
    group = pilot_row["Coverage_Group"].strip()
    point = pilot_row["Coverpoint"].strip()
    name = pilot_row["Bin_Name"].strip()
    return any(
        candidate in coverage
        for candidate in (
            f"covergroup {group}, coverpoint {point}, bins {name}",
            f"Python point {group}.{point}.{name}",
            f"Python point {group}.{name}",
        )
    ) or f"({bin_id})" in coverage


def test_active_pilot_has_global_unique_identifiers_and_mappings():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )

    summary = validate_pilot_schema(pilot_path)

    assert summary == {"rows": 784, "bin_ids": 784, "mapping_keys": 784, "legacy_ids": 4}


def _canonical_ifu_blocks(rows):
    repo_root = Path(__file__).resolve().parents[7]
    pilot_by_id = _load_pilot_rows(
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    exact_index, group_bin_index = _pilot_mapping_indexes(pilot_by_id)
    scope = json.loads(Path(__file__).with_name("ifu343_scope.json").read_text())
    assert scope["scope_count"] == 343
    assert tuple(scope["section_counts"]) == IFU_V3_CANONICAL_BLOCK_LEAF_COUNTS
    expected = [bid for block in scope["blocks"] for bid in block]
    assert len(expected) == len(set(expected)) == 343
    by_id = {}
    for row in rows[1:]:
        ids = _coverage_bin_ids(
            row[8], pilot_by_id, exact_index, group_bin_index
        )
        for bid in ids & set(expected):
            assert ids == {bid}, ("ambiguous canonical mapping", bid)
            assert bid not in by_id, ("duplicate canonical mapping", bid)
            by_id[bid] = row
    assert set(by_id) == set(expected), ("missing canonical bins", set(expected) - set(by_id))
    blocks = [[by_id[bid] for bid in block] for block in scope["blocks"]]
    assert tuple(map(len, blocks)) == IFU_V3_CANONICAL_BLOCK_LEAF_COUNTS
    return blocks


def test_jiabowen_ifu_owner_blocks_follow_v3_rtl_baseline():
    repo_root = Path(__file__).resolve().parents[7]
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.reader(handle))
    _assert_ifu_v3_owner_blocks(rows)


def _assert_ifu_v3_owner_blocks(rows):
    tp_id = rows[0].index("TP_ID")
    pending = [row for row in rows[1:] if row[tp_id].strip() == IFU_V3_PENDING_CACHEABLE_TP_ID]
    assert len(pending) == 1, ("expected one pending IFU cacheable testpoint", pending)
    pending_row = pending[0]
    assert pending_row[4].strip() and pending_row[9].strip() == "UNMAPPED", pending_row
    assert all(not pending_row[rows[0].index(field)].strip()
               for field in ("coverage", "testcase", "evidence")), pending_row

    marker_indices = [
        index for index, row in enumerate(rows)
        if row[1].strip() == "IFU" and any(value.strip().startswith("V3 ") for value in row[2:4])
    ]
    assert len(marker_indices) == 4

    owner_blocks = []
    for marker_index in marker_indices:
        marker = rows[marker_index]
        marker_depth = next(index for index, value in enumerate(marker[:5]) if value.strip())
        block_end = len(rows)
        for index in range(marker_index + 1, len(rows)):
            if any(rows[index][depth].strip() for depth in range(marker_depth + 1)):
                block_end = index
                break
        owner_blocks.append(rows[marker_index:block_end])

    assert pending_row in owner_blocks[0], ("pending IFU testpoint outside cacheable block", pending_row)
    mapped_marker_blocks = [
        [row for row in block if row[4].strip() and row is not pending_row]
        for block in owner_blocks
    ]
    assert tuple(map(len, mapped_marker_blocks)) == IFU_V3_OWNER_MARKER_BLOCK_LEAF_COUNTS

    for block in owner_blocks:
        assert "V3" in "".join(block[0])
        block_text = "\n".join("|".join(row) for row in block)
        assert not (IFU_V3_FORBIDDEN_OWNER_TERMS & set(re.findall(
            r"ifu_instr_boundary_v2|targetFault|target fault|s3_valid|s3_icacheMeta|"
            r"s3_reqIsUncache|prevLast|lastInstrIsHalfRvi|fixedTwoFetchRange|"
            r"firstPredTakenIdx",
            block_text,
        )))
        for row in block:
            if not row[4].strip():
                continue
            assert all(row[column].strip() for column in (5, 6, 7))
            if row is not pending_row:
                assert row[9].strip() in {"MODELED", "PARTIAL", "HIT", "BLOCKED"}, row

    canonical_blocks = _canonical_ifu_blocks(rows)
    # Match the documented cacheable leaves to the immutable scoped bins.
    assert {row[tp_id] for row in mapped_marker_blocks[0]} == {row[tp_id] for row in canonical_blocks[0]}
    assert (
        tuple(sum(bool(row[4].strip()) for row in block) for block in canonical_blocks)
        == IFU_V3_CANONICAL_BLOCK_LEAF_COUNTS
    )
    assert sum(IFU_V3_CANONICAL_BLOCK_LEAF_COUNTS) == 343
    for block in canonical_blocks:
        for row in block:
            if row[4].strip():
                assert row[9].strip() != "UNMAPPED"


def test_current_ifu_contract_rows_reject_obsolete_6220_signal_semantics():
    repo_root = Path(__file__).resolve().parents[7]
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        physical_rows = list(csv.reader(handle))

    fields = physical_rows[0]
    canonical_rows = [
        dict(zip(fields, row, strict=True))
        for block in _canonical_ifu_blocks(physical_rows)
        for row in block
        if row[4].strip()
    ]
    assert len(canonical_rows) == 343

    pilot_by_id = _load_pilot_rows(pilot_path)
    exact_index, group_bin_index = _pilot_mapping_indexes(pilot_by_id)
    mapped = {}
    for row in canonical_rows:
        bin_ids = _coverage_bin_ids(
            row["coverage"], pilot_by_id, exact_index, group_bin_index
        )
        assert len(bin_ids) == 1
        bin_id = bin_ids.pop()
        assert bin_id not in mapped
        mapped[bin_id] = row

    for bin_id, row in mapped.items():
        active_contract = " | ".join(
            row[field]
            for field in ("五级测试点", "Condition", "Checkpoint", "Object")
        )
        assert IFU_V3_OBSOLETE_6220_CONTRACT.search(active_contract) is None, bin_id

    assert set(mapped) <= set(pilot_by_id)
    for bin_id in mapped:
        pilot = pilot_by_id[bin_id]
        active_contract = " | ".join(
            pilot[field]
            for field in ("映射测试点路径", "建议采样事件", "建议观测对象", "命中判据")
        )
        assert IFU_V3_OBSOLETE_6220_CONTRACT.search(active_contract) is None, bin_id

    for bin_id in {
        "BIN-427",
        "BIN-849",
        "BIN-872",
        "BIN-897",
        "BIN-941",
        "BIN-946",
        "BIN-947",
    }:
        active_contract = " | ".join(
            mapped[bin_id][field]
            for field in ("五级测试点", "Condition", "Checkpoint", "Object")
        )
        assert "blockSel" in active_contract
        assert "isCrossBlockInstr" in active_contract

    half_state_bins = {
        "BIN-858",
        "BIN-859",
        "BIN-860",
        "BIN-861",
        "BIN-862",
        "BIN-863",
        "BIN-866",
        "BIN-867",
        "BIN-920",
        "BIN-921",
        "BIN-922",
        "BIN-948",
        "BIN-950",
        "BIN-951",
        "BIN-953",
        "BIN-957",
        "BIN-960",
        "BIN-1037",
        "BIN-1038",
        "BIN-1039",
        "BIN-1041",
        "BIN-1083",
        "BIN-1119",
        "BIN-1120",
        "BIN-1122",
    }
    for bin_id in half_state_bins:
        active_contract = " | ".join(
            mapped[bin_id][field]
            for field in ("五级测试点", "Condition", "Checkpoint", "Object")
        )
        assert "halfRviInfo" in active_contract or "EndHalfRviInfo" in active_contract


def test_jiabowen_owner_event_bins_are_exactly_mapped_once():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )
    pilot_by_id = _load_pilot_rows(pilot_path)
    exact_index, group_bin_index = _pilot_mapping_indexes(pilot_by_id)
    owner_ids = {spec.bin_id for spec in OWNER_V3_BIN_SPECS}
    mapped = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = _coverage_bin_ids(
                row["coverage"], pilot_by_id, exact_index, group_bin_index
            ) & owner_ids
            if not bin_ids:
                continue
            assert len(bin_ids) == 1
            bin_id = bin_ids.pop()
            assert bin_id not in mapped
            assert row["status"] in {"MODELED", "HIT", "PARTIAL", "BLOCKED"}
            assert row["evidence"] == ""
            mapped[bin_id] = row

    assert set(mapped) == owner_ids
    assert all(
        row["status"] in {"MODELED", "HIT", "PARTIAL", "BLOCKED"}
        for row in mapped.values()
    )
    assert {
        bin_id for bin_id, row in mapped.items() if row["status"] == "BLOCKED"
    } <= OWNER_V3_BLOCKED_BIN_IDS
    assert all(mapped[bin_id]["status"] != "HIT" for bin_id in OWNER_V3_BLOCKED_BIN_IDS)


def _owner_runtime_producer_bin_ids() -> set[str]:
    result = {rule.bin_id for rule in OWNER_V3_SOURCE_RULES}
    for module in (
        cacheable_pipeline_funcov,
        compact_funcov,
        mmio_nc_owner_sampler,
    ):
        tree = ast.parse(Path(module.__file__).read_text(encoding="utf-8"))
        for function in (
            node
            for node in ast.walk(tree)
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef))
        ):
            has_runtime_mark = any(
                isinstance(node, ast.Call)
                and (
                    isinstance(node.func, ast.Name)
                    and node.func.id == "mark_owner_v3_checked"
                )
                for node in ast.walk(function)
            )
            if not has_runtime_mark:
                continue
            result.update(
                str(node.value)
                for node in ast.walk(function)
                if isinstance(node, ast.Constant)
                and isinstance(node.value, str)
                and re.fullmatch(r"BIN-\d+", node.value)
            )
    return result


def _resolve_instr_uncache_mark_indices(tree: ast.AST) -> set[int]:
    result: set[int] = set()

    def integer_constants(node: ast.AST) -> set[int]:
        if isinstance(node, ast.Constant) and isinstance(node.value, int):
            return {int(node.value)}
        if isinstance(node, ast.IfExp):
            return integer_constants(node.body) | integer_constants(node.orelse)
        return set()

    for function in (
        node for node in ast.walk(tree) if isinstance(node, ast.FunctionDef)
    ):
        assignments = {
            target.id: node.value
            for node in ast.walk(function)
            if isinstance(node, ast.Assign)
            for target in node.targets
            if isinstance(target, ast.Name)
        }
        for call in (
            node
            for node in ast.walk(function)
            if isinstance(node, ast.Call)
            and isinstance(node.func, ast.Name)
            and node.func.id == "_mark"
            and len(node.args) >= 2
        ):
            index_arg = call.args[1]
            result.update(integer_constants(index_arg))
            if not isinstance(index_arg, ast.Name):
                continue
            for loop in (
                node
                for node in ast.walk(function)
                if isinstance(node, ast.For)
                and isinstance(node.target, (ast.Tuple, ast.List))
                and node.target.elts
                and isinstance(node.target.elts[0], ast.Name)
                and node.target.elts[0].id == index_arg.id
                and isinstance(node.iter, ast.Name)
            ):
                values = assignments.get(loop.iter.id)
                if not isinstance(values, (ast.Tuple, ast.List)):
                    continue
                result.update(
                    int(item.elts[0].value)
                    for item in values.elts
                    if isinstance(item, (ast.Tuple, ast.List))
                    and item.elts
                    and isinstance(item.elts[0], ast.Constant)
                    and isinstance(item.elts[0].value, int)
                )
    return result


def _literal_recorder_mark_keys(repo_root: Path) -> set[tuple[str, str]]:
    result: set[tuple[str, str]] = set()
    sampler_root = repo_root / "src/test/python/Frontend/env/funcov"
    for path in sampler_root.rglob("*.py"):
        tree = ast.parse(path.read_text(encoding="utf-8"))
        result.update(
            (str(node.args[0].value), str(node.args[1].value))
            for node in ast.walk(tree)
            if isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and node.func.attr == "mark"
            and len(node.args) >= 2
            and isinstance(node.args[0], ast.Constant)
            and isinstance(node.args[0].value, str)
            and isinstance(node.args[1], ast.Constant)
            and isinstance(node.args[1].value, str)
        )
    return result


def test_modeled_jiabowen_runtime_producer_gap_inventory_is_current():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )
    testpoint_path = (
        repo_root
        / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    )
    pilot_rows = _load_pilot_rows(pilot_path)
    exact_index, group_bin_index = _pilot_mapping_indexes(pilot_rows)
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.DictReader(handle))

    owner_producers = _owner_runtime_producer_bin_ids()
    instr_tree = ast.parse(
        Path(instr_uncache_sampler.__file__).read_text(encoding="utf-8")
    )
    instr_indices = _resolve_instr_uncache_mark_indices(instr_tree)
    direct_keys = _literal_recorder_mark_keys(repo_root)
    missing = []
    canonical_ids = {bid for block in json.loads(
        Path(__file__).with_name("ifu343_scope.json").read_text()
    )["blocks"] for bid in block}
    for physical_line, row in enumerate(rows, start=2):
        ids = _coverage_bin_ids(
            row["coverage"], pilot_rows, exact_index, group_bin_index
        )
        if not (ids & canonical_ids):
            continue
        if not row["Checkpoint"].strip() or row["status"] != "MODELED":
            continue
        bin_ids = sorted(ids & canonical_ids)
        assert len(bin_ids) == 1, (physical_line, bin_ids, row["coverage"])
        bin_id = bin_ids[0]
        pilot = pilot_rows[bin_id]
        if bin_id in {spec.bin_id for spec in OWNER_V3_BIN_SPECS}:
            produced = bin_id in owner_producers
        elif pilot["Coverage_Group"] == INSTR_UNCACHE_OWNER_GROUP:
            produced = int(pilot["Bin_Name"].rsplit("_", 1)[1]) in instr_indices
        else:
            produced = (pilot["Coverage_Group"], pilot["Bin_Name"]) in direct_keys
        if not produced:
            missing.append((physical_line, bin_id, pilot["Coverage_Group"], pilot["Bin_Name"]))

    # A producer gap is a closure-work inventory, not a MODELED status gate.
    assert {item[1] for item in missing} == MODELED_RUNTIME_PRODUCER_GAP_BIN_IDS


def test_legacy_bpu_ftq_rows_are_unmapped_and_cannot_enter_runtime_model():
    repo_root = Path(__file__).resolve().parents[7]
    pilot_path = (
        repo_root
        / "src/test/python/Frontend/docs/03_funcov_model/frontend_bt_functional_coverage_pilot.csv"
    )

    with pilot_path.open(encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.DictReader(handle))

    active = [row for row in rows if row["Coverpoint"].strip()]
    legacy_bpu_ftq = [row for row in rows if "旧BPU_FTQ" in row["映射测试点路径"]]

    assert len(active) == 626
    assert {row["Bin_ID"] for row in active} == {
        *(f"BIN-{index:03d}" for index in range(401, 424)),
        *(f"BIN-{index:03d}" for index in range(424, 433)),
        *(f"BIN-{index:03d}" for index in range(501, 542)),
        *(f"BIN-{index:03d}" for index in range(601, 619) if index != 611),
        *(f"BIN-{index:03d}" for index in range(620, 627)),
        *(f"BIN-{index:03d}" for index in range(628, 632)),
        *(f"BIN-{index:03d}" for index in range(633, 637)),
        "BIN-638",
        "BIN-769",
        *(f"BIN-{index:03d}" for index in range(770, 781)),
        "BIN-641",
        "BIN-642",
        "BIN-645",
        *(f"BIN-{index:03d}" for index in range(674, 676)),
        *(f"BIN-{index:03d}" for index in range(650, 674)),
        *(f"BIN-{index:03d}" for index in range(677, 686)),
        *(f"BIN-{index:03d}" for index in range(686, 717) if index not in (697, 716)),
        *(f"BIN-{index:03d}" for index in range(717, 759) if index not in (725, 729, 730)),
        *(f"BIN-{index:03d}" for index in range(759, 781)),
        *(f"BIN-{index:03d}" for index in range(801, 1132)),
        *(f"BIN-{index}" for index in range(1132, 1140)),
        *(f"BIN-{index}" for index in range(1140, 1187)),
        *(f"BIN-{index}" for index in range(1187, 1193)),
    }
    assert legacy_bpu_ftq
    assert all(not row["Coverpoint"].strip() for row in legacy_bpu_ftq)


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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in MMIO_NC_OWNER_BIN_IDS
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
    exact_index, group_bin_index = _pilot_mapping_indexes(pilot_rows)

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = _coverage_bin_ids(
                row["coverage"], pilot_rows, exact_index, group_bin_index
            ) & MMIO_NC_OWNER_BIN_IDS
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
            assert bin_id not in mapped_rows
            pilot = pilot_rows[bin_id]
            assert _coverage_matches_pilot_mapping(row["coverage"], pilot, bin_id)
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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in INSTR_UNCACHE_OWNER_BIN_IDS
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
    exact_index, group_bin_index = _pilot_mapping_indexes(pilot_rows)

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                _coverage_bin_ids(
                    row["coverage"], pilot_rows, exact_index, group_bin_index
                )
                & INSTR_UNCACHE_OWNER_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
            assert bin_id not in mapped_rows
            pilot = pilot_rows[bin_id]
            assert _coverage_matches_pilot_mapping(row["coverage"], pilot, bin_id)
            assert row["status"] in {"MODELED", "PARTIAL", "HIT"}
            assert row["evidence"] == ""
            mapped_rows[bin_id] = row

    assert set(mapped_rows) == INSTR_UNCACHE_OWNER_BIN_IDS
    assert all("sv-point:" in row["coverage"] for row in mapped_rows.values())
    assert {
        row["coverage"].split("sv-point:", 1)[1].split(":", 1)[0].strip()
        for row in mapped_rows.values()
    } == {
        "ifu_cfvec_funcov.sv",
        "ifu_uncache_transaction_funcov.sv",
        "instr_uncache_entry_protocol_funcov.sv",
    }
    assert sum(row["status"] == "HIT" for row in mapped_rows.values()) == 38
    assert sum(row["status"] == "MODELED" for row in mapped_rows.values()) == 0
    assert sum(row["status"] == "PARTIAL" for row in mapped_rows.values()) == 0


def test_pilot_schema_rejects_duplicate_bin_id(tmp_path):
    pilot_path = tmp_path / "pilot.csv"
    pilot_path.write_text(
        "Bin_ID,Coverage_Group,Coverpoint,Bin_Name,建议试点用例\n"
        "BIN-001,group_a,point_a,bin_a,case_a\n"
        "BIN-001,group_b,point_b,bin_b,case_b\n",
        encoding="utf-8-sig",
    )

    with pytest.raises(ValueError, match="duplicate Bin_ID BIN-001"):
        validate_pilot_schema(pilot_path)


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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in ICACHE_MAINPIPE_S2_ECC_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_MAINPIPE_S2_ECC_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                set(re.findall(r"BIN-\d+", row["coverage"]))
                & ICACHE_MAINPIPE_S2_ECC_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in ICACHE_MAINPIPE_ALIGNMENT_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_MAINPIPE_ALIGNMENT_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                set(re.findall(r"BIN-\d+", row["coverage"]))
                & ICACHE_MAINPIPE_ALIGNMENT_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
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
        pilot_rows = {row["Bin_ID"]: row for row in csv.DictReader(handle) if row["Bin_ID"] in IFU_FUNCOV_BIN_IDS}

    assert set(pilot_rows) == IFU_FUNCOV_BIN_IDS
    exact_index, group_bin_index = _pilot_mapping_indexes(pilot_rows)

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = _coverage_bin_ids(
                row["coverage"], pilot_rows, exact_index, group_bin_index
            ) & IFU_FUNCOV_BIN_IDS
            if not bin_ids:
                continue

            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
            assert bin_id not in mapped_rows, bin_id
            assert all(row[column].strip() for column in ("Condition", "Checkpoint", "Object"))
            assert "构造V3" not in row["Condition"] + row["Checkpoint"]

            pilot = pilot_rows[bin_id]
            assert _coverage_matches_pilot_mapping(row["coverage"], pilot, bin_id)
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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in IFU_CACHEABLE_PIPELINE_BIN_IDS
        }
    assert set(pilot_rows) == IFU_CACHEABLE_PIPELINE_BIN_IDS
    exact_index, group_bin_index = _pilot_mapping_indexes(pilot_rows)

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = (
                _coverage_bin_ids(
                    row["coverage"], pilot_rows, exact_index, group_bin_index
                )
                & IFU_CACHEABLE_PIPELINE_BIN_IDS
            )
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
            assert bin_id not in mapped_rows, bin_id
            assert all(
                row[column].strip()
                for column in ("Condition", "Checkpoint", "Object")
            )

            pilot = pilot_rows[bin_id]
            assert _coverage_matches_pilot_mapping(row["coverage"], pilot, bin_id)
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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in ICACHE_PREFETCH_FUNCOV_BIN_IDS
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
            bin_id = bin_ids.pop()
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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in ICACHE_MISSUNIT_FUNCOV_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_MISSUNIT_FUNCOV_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = set(re.findall(r"BIN-\d+", row["coverage"])) & ICACHE_MISSUNIT_FUNCOV_BIN_IDS
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in ICACHE_WAYLOOKUP_FUNCOV_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_WAYLOOKUP_FUNCOV_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = set(re.findall(r"BIN-\d+", row["coverage"])) & ICACHE_WAYLOOKUP_FUNCOV_BIN_IDS
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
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
            row["Bin_ID"]: row
            for row in csv.DictReader(handle)
            if row["Bin_ID"] in ICACHE_HITMISS_FUNCOV_BIN_IDS
        }
    assert set(pilot_rows) == ICACHE_HITMISS_FUNCOV_BIN_IDS

    mapped_rows = {}
    with testpoint_path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            bin_ids = set(re.findall(r"BIN-\d+", row["coverage"])) & ICACHE_HITMISS_FUNCOV_BIN_IDS
            if not bin_ids:
                continue
            assert len(bin_ids) == 1, row["coverage"]
            bin_id = bin_ids.pop()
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


def test_instr_uncache_model_emits_atomic_current_v3_half_contract():
    snapshot = instr_uncache_model.current_v3_contract_snapshot()

    # Follow the current kunminghu-v3 merge parent instead of a frozen SHA.
    root = Path(__file__).resolve().parents[7]
    merges = subprocess.check_output(
        ["git", "log", "--first-parent", "--merges", "--format=%P%x00%s", "HEAD"],
        cwd=root, text=True,
    )
    expected = next(
        parents.split()[1] for parents, subject in
        (line.split("\0", 1) for line in merges.splitlines())
        if "kunminghu-v3" in subject and len(parents.split()) >= 2
    )
    assert snapshot["design_baseline"] == expected
    assert snapshot["half_state_contract"] == "Valid EndHalfRviInfo / halfRviInfo"
    assert snapshot["legacy_aliases_input_only"] is True


def test_canonical_scope_survives_row_movement_and_rejects_missing_or_duplicate():
    root = Path(__file__).resolve().parents[7]
    path = root / "src/test/python/Frontend/docs/02_testpoint/Frontend_testpoint_v1.0.csv"
    with path.open(encoding="utf-8-sig", newline="") as handle:
        rows = list(csv.reader(handle))
    blocks = _canonical_ifu_blocks(rows)
    assert _canonical_ifu_blocks([rows[0], *reversed(rows[1:])]) == blocks
    target = blocks[0][0]
    with pytest.raises(AssertionError, match="duplicate canonical mapping"):
        _canonical_ifu_blocks([*rows, target])
    with pytest.raises(AssertionError, match="missing canonical bins"):
        _canonical_ifu_blocks([row for row in rows if row is not target])
