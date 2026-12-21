"""Historical refill-isolation names retained for pilot-schema compatibility."""

ICACHE_REFILL_ISOLATION_BINS = {
    (denied, beat): f"fault_then_clean_b2b_{kind}_{beat}"
    for denied, kind in ((0, "corrupt"), (1, "denied"))
    for beat in ("beat0", "beat1", "both")
}
ICACHE_REFILL_ISOLATION_POINT = "refill_exception_isolation"
