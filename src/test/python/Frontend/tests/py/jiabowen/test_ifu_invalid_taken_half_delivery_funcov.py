"""Check predecode probe names against the generated inventory."""

from pathlib import Path

from tests.py.jiabowen.test_ifu_compact_functional_coverage import _PREFIX


def test_predecode_probes_exist_in_signal_inventory():
    root = Path(__file__).resolve().parents[7]
    names = {line[len("  - name: "):].strip() for line in
             (root / "build-frontend/pylib-verilator/Frontend/Frontend_offset.yaml").read_text().splitlines()
             if line.startswith("  - name: ")}
    # These are exact generated sources, not invented pdInfo defaults.
    assert "Frontend_top.Frontend.inner_ifu._s1_alignedInstrValid_T" in names
    for lane in range(4):
        for stage in ("s1", "s2"):
            assert _PREFIX + f"{stage}_alignedPdInfoVec_{lane}_brAttribute_branchType" in names
