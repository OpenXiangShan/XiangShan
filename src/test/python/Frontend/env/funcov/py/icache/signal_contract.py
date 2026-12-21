"""Cycle-equivalent aliases for the current V3 ICache simulation interface."""

ICACHE = "Frontend_top.Frontend.inner_icache."
MAIN = ICACHE + "mainPipe."
PREFETCH = ICACHE + "prefetcher."
MISS = ICACHE + "missUnit."

# ICache wires these MissUnit registers directly to MainPipe's response.
# The input TileLink D beat can already belong to a different refill.
MISS_RESPONSE_ERROR_PATHS = {
    "corrupt": (
        MISS + "corruptReg",
        MAIN + "io_missResp_bits_corrupt",
        "inner_icache.mainPipe.io_missResp_bits_corrupt",
    ),
    "denied": (
        MISS + "deniedReg",
        MAIN + "io_missResp_bits_denied",
        "inner_icache.mainPipe.io_missResp_bits_denied",
    ),
}

# Request-local ITLB/PMP exceptions, before registered TileLink errors are merged.
MAIN_EXCEPTIONS = tuple((MAIN + f"s1_exception_{req}_value",) for req in range(2))
# Final to-IFU exceptions include TileLink errors. The generated ICache aliases
# remain readable when the simulator optimizes away MainPipe's output ports.
TO_IFU_EXCEPTIONS = tuple(
    (
        "Frontend_top.Frontend._inner_icache_io_toIfu_req_bits_info_"
        f"{req}_icacheMeta_exception_value",
        MAIN + f"io_toIfu_req_bits_info_{req}_icacheMeta_exception_value",
        ICACHE + f"io_toIfu_req_bits_info_{req}_icacheMeta_exception_value",
        ICACHE + f"__Vtogcov__io_toIfu_req_bits_info_{req}_icacheMeta_exception_value",
    )
    for req in range(2)
)

TO_IFU_VALID = (MAIN + "io_toIfu_req_valid", ICACHE + "__Vtogcov__io_toIfu_req_valid")


def half_aligned_cross_line(pruned_start, end_position):
    """Helpers.isCrossLine for V3's 64B block / 32B half-align configuration.

    vAddr.addr omits the instruction byte-offset bit: addr[4] is PC[5].
    Unknown inputs must not imply a non-crossing request.
    """
    if pruned_start is None or end_position is None:
        return None
    return (int(pruned_start) >> 4) & (int(end_position) >> 4) & 1
