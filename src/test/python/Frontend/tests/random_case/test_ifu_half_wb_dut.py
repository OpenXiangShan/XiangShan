"""Cacheable half-RVI cancellation during a registered WB collision."""
import os

import pytest

from env.runtime.fixtures import dut, env, frontend_init_config

from .ifu_half_wb import DELAY, OUT, PRED, SEEDS, check_collision, make_collision
from .test_ifu_half_redirect_dut import IFU, PROBES, run_half_case


CASES = tuple(make_collision(seed) for seed in SEEDS)
FTQ = "Frontend_top.Frontend.inner_ftq."
WB_PROBES = {
    **PROBES,
    **{stem: IFU + stem for stem in (
        "wbValid", "wbEnable", "s2_wbNotFlush", "checkFlushWb_select", "wbPrevIBufEnqPtr_value",
        "s2_prevIBufEnqPtr_value", "wbInstrCount", "s1_prevIBufEnqPtrDup_dup_1_value",
        "uncacheRedirect_valid", "s2_fixedInstrValid", "s1_firstEndIsHalfRvi", "s0_flushFromBpu",
        "predChecker.mispredIdx_valid", "predChecker.mispredIdx_bits", "predChecker.wbValid",
        "predChecker.mispredIdxNext_valid", "predChecker.mispredIdxNext_bits", "predChecker.fixedIsJumpNext",
        *(f"{block}_{field}" for block in ("s2_firstEndHalfRvi", "wbFirstEndHalfRvi", "wbTotalEndHalfRvi")
          for field in ("valid", "bits_pc_addr", "bits_data")),
        *("wbAlignFetchBlock_0_" + field for field in ("ftqIdx_flag", "ftqIdx_value", "startVAddr_addr")),
        *(PRED + field for field in ("valid", "bits_invalidTaken", "bits_notCfiTaken", "bits_taken",
          "bits_blockSel", "bits_isCrossBlockInstr", "bits_endOffset", "bits_target_addr", "bits_isRVC",
          "bits_attribute_branchType", "bits_attribute_rasAction")),
        *(OUT + field for field in ("target", "pc", "ftqIdx_flag", "ftqIdx_value", "ftqOffset",
          "attribute_branchType", "attribute_rasAction", "taken", "canTrain", "isRVC", "isMisPred")),
    )},
    **{stem: FTQ + stem for stem in (
        "resolveQueue_io_backendRedirectPtr_flag", "resolveQueue_io_backendRedirectPtr_value",
        "backendRedirect_bits_ftqOffset",
        "backendRedirect_valid", "redirect_1_valid", "redirect_1_bits_ftqIdx_flag", "redirect_1_bits_ftqIdx_value",
        "redirect_1_bits_ftqOffset", "redirect_1_bits_pc", "io_toBpu_redirect_bits_target_addr", "aheadIdxMatch",
        "redirectReg_valid", "redirectReg_bits_pc", "redirectReg_bits_ftqIdx_flag", "redirectReg_bits_ftqIdx_value",
        "redirectReg_bits_ftqOffset", "redirectReg_bits_target", "redirectReg_bits_taken",
        "redirectReg_bits_debugIsCtrl", "redirectReg_bits_level", "ifuRedirect_valid", "ifuResolve_valid",
    )},
}


def collision_probes(case):
    # Four possible shifts from the low two bits of the actual IBuffer pointer.
    probes = WB_PROBES.copy()
    for lane in range(case.prefix_count, case.prefix_count + 4):
        pc = f"s2_alignedInstrPcVec_{lane}_addr"
        probes[pc] = IFU + pc
        for stem in (f"instrs_{lane}", f"ftqPtr_{lane}_flag", f"ftqPtr_{lane}_value",
                     f"isRvc_{lane}", f"instrEndOffset_{lane}_offset"):
            name = "io_toIBuffer_bits_" + stem
            probes[name] = IFU + name
        for field in ("valid", "data", "isRvc", "isPredTaken", "invalidTaken",
                      "blockSel", "isCrossBlockInstr", "endOffset"):
            name = f"s2_alignedInstrVec_{lane}_{field}"
            probes[name] = IFU + name
    return probes


@pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1" or os.getenv("TB_IFU_HALF_WB") != "1",
    reason="requires a Coord half-RVI WB grant",
)
@pytest.mark.parametrize("case", CASES, ids=lambda case: case.name)
def test_native_half_wb(env, case):
    run_half_case(env, case, "cacheable/half-wb", DELAY, collision_probes(case), check_collision)
