"""Offline selection of current canonical CSV; never copy or alter its content."""
import hashlib

import pytest

from .testpoint_catalog import build_catalog


def test_catalog_hashes_actual_chosen_csv():
    from .testpoint_catalog import DEFAULT_SOURCE
    before = DEFAULT_SOURCE.read_bytes()
    result = build_catalog(DEFAULT_SOURCE)
    assert result["source_sha256"] == hashlib.sha256(before).hexdigest()
    assert DEFAULT_SOURCE.read_bytes() == before


def test_reviewed_testpoint_move_requires_exact_semantics():
    from .scenario_testpoint_mapping import _resolve_testpoint_ids
    from .testpoint_catalog import DEFAULT_SOURCE

    catalog = build_catalog(DEFAULT_SOURCE)
    old_id, moved_id, sv_id = "TP-9E9B3ECAF7B8", "TP-F0A234CD3E54", "TP-F993779EE43A"
    current = next(item for item in catalog["testpoints"] if item["testpoint_id"] == sv_id)
    # The SV migration replaced only the coverage field of this reviewed row.
    moved = dict(current, testpoint_id=moved_id, coverage=(
        "covergroup two_fetch_cross_block, coverpoint boundary_kind, bins rvi_stitch (BIN-529)"
    ))
    assert _resolve_testpoint_ids((old_id,), {sv_id: current, moved_id: moved}) == (sv_id,)
    assert _resolve_testpoint_ids((old_id,), {moved_id: moved}) == (moved_id,)
    assert _resolve_testpoint_ids((old_id,), {}) == (old_id,)
    for field in ("condition", "checkpoint", "object", "coverage"):
        changed = {**moved, field: moved[field] + " semantic change"}
        with pytest.raises(ValueError, match="changed semantics"):
            _resolve_testpoint_ids((old_id,), {moved_id: changed})
