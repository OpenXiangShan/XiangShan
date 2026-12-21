"""Historical ICache bin metadata retained for CSV compatibility."""

import csv
from pathlib import Path


def _load_historical_bin_keys() -> frozenset[tuple[str, str]]:
    pilot_csv = (
        Path(__file__).resolve().parents[4]
        / "docs"
        / "03_funcov_model"
        / "frontend_bt_functional_coverage_pilot.csv"
    )
    with pilot_csv.open(encoding="utf-8-sig", newline="") as handle:
        return frozenset(
            (row["Coverage_Group"].strip(), row["Bin_Name"].strip())
            for row in csv.DictReader(handle)
            if row["Coverpoint"].strip()
            and row["Coverage_Group"].strip().startswith("icache_")
        )


_ICACHE_BIN_KEYS = _load_historical_bin_keys()
ICACHE_MAINPIPE_SAMPLER_BIN_KEYS = frozenset(
    key for key in _ICACHE_BIN_KEYS if key[0].startswith("icache_mainpipe_")
)
ICACHE_PREFETCHPIPE_SAMPLER_BIN_KEYS = frozenset(
    key for key in _ICACHE_BIN_KEYS if key[0].startswith("icache_prefetchpipe_")
)
ICACHE_MISSUNIT_SAMPLER_BIN_KEYS = frozenset(
    key for key in _ICACHE_BIN_KEYS if key[0].startswith("icache_missunit_")
)
ICACHE_WAYLOOKUP_SAMPLER_BIN_KEYS = frozenset(
    key for key in _ICACHE_BIN_KEYS if key[0].startswith("icache_waylookup_")
)
ICACHE_HITMISS_SAMPLER_BIN_KEYS = frozenset(
    key for key in _ICACHE_BIN_KEYS if key[0] in {"icache_hit_path", "icache_miss_path"}
)
ICACHE_DATA_ECC_IBUFFER_SAMPLER_BIN_KEYS = frozenset(
    key for key in _ICACHE_BIN_KEYS if key[0] == "icache_data_ecc_ibuffer"
)
