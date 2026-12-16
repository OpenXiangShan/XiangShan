"""BIN-951 controls. Synthetic samples are fixtures, never DUT receipts."""
from types import SimpleNamespace

import pytest

from tests.py.jiabowen.test_ifu_half_redirect_funcov import _replay, _samples

from .ifu_half_redirect import BASE, SPLIT_PC, NoTargetWindow, make_case
from .ifu_half_wb import BLOCK, OUT, PRED, check_collision, make_collision
from .test_ifu_half_redirect_dut import IFU, LANES, aliases, attach
from .test_ifu_half_wb_dut import CASES, collision_probes


def _paths(case):
    return {**collision_probes(case), **{s: IFU + s for s in LANES}}


def _collision_rows(case):
    # The successor fires during the sole held edge. Its first stitch
    # becomes visible on the collision itself, unlike the delay-16 case.
    rows = _samples(case)
    second_hold = rows.pop(5)
    for index, row in enumerate(rows):
        row["cycle"] = 100 + index
        for key in collision_probes(case):
            row.setdefault(key, 0)
    saved, req, kill, clear = rows[3:7]
    for key, value in second_hold.items():
        if key.startswith("redirect") or key in ("control", "level", "taken"):
            req[key] = value
    saved.update(s1_prevIBufEnqPtrDup_dup_0_value=43, s1_prevIBufEnqPtrDup_dup_1_value=43,
                 s1_firstEndIsHalfRvi=1)
    count = case.prefix_count + 1
    lane = 3 + case.prefix_count
    for row in (req, kill):
        row.update(s1_prevIBufEnqPtrDup_dup_0_value=25, s1_prevIBufEnqPtrDup_dup_1_value=25,
                   s2_prevIBufEnqPtr_value=43, s2_firstEndHalfRvi_valid=1,
                   s2_firstEndHalfRvi_bits_pc_addr=SPLIT_PC >> 1,
                   s2_firstEndHalfRvi_bits_data=case.word(SPLIT_PC) & 0xFFFF,
                   s2_fixedInstrValid=((1 << count) - 1) << 3,
                   io_toIBuffer_bits_enqEnable=((1 << count) - 1) << 3,
                   io_toIBuffer_bits_valid=((1 << 30) - 1) << 3)
        row["predChecker.mispredIdx_valid"] = 1
        row["predChecker.mispredIdx_bits"] = lane
        row[f"s2_alignedInstrVec_{lane}_valid"] = 1
        row[f"s2_alignedInstrVec_{lane}_data"] = case.word(case.jal_pc)
        row[f"s2_alignedInstrVec_{lane}_endOffset"] = count
        row[f"s2_alignedInstrPcVec_{lane}_addr"] = case.jal_pc >> 1
    req.update(wbEnable=1, count=25)
    req[f"io_toIBuffer_bits_ftqPtr_{lane}_value"] = 4
    req[f"io_toIBuffer_bits_instrs_{lane}"] = case.word(case.jal_pc)
    req[f"io_toIBuffer_bits_instrEndOffset_{lane}_offset"] = count
    kill["backendRedirect_bits_ftqOffset"] = 3
    kill.update(s1_alignedInstrPcVec_1_addr=SPLIT_PC >> 1, s1_alignedInstrVec_1_data=case.word(SPLIT_PC),
                s1_alignedInstrPcVec_2_addr=0, s1_alignedInstrVec_2_data=0,
                s2_wbNotFlush=1, wbValid=1, wbRedirect_valid=1, io_toFtq_wbRedirect_valid=1,
                wbPrevIBufEnqPtr_value=43, wbInstrCount=count, wbAlignFetchBlock_0_ftqIdx_value=4,
                wbAlignFetchBlock_0_startVAddr_addr=BLOCK >> 1, count=17, io_fromICache_req_ready=1)
    for which in ("First", "Total"):
        prefix = f"wb{which}EndHalfRvi_"
        kill[prefix + "valid"] = 1
        kill[prefix + "bits_pc_addr"] = SPLIT_PC >> 1
        kill[prefix + "bits_data"] = case.word(SPLIT_PC) & 0xFFFF
    for key, value in {
        "predChecker.mispredIdxNext_bits": lane, "predChecker.mispredIdxNext_valid": 1,
        "predChecker.wbValid": 1, "predChecker.fixedIsJumpNext": 1, PRED + "valid": 1,
        PRED + "bits_endOffset": count, PRED + "bits_attribute_branchType": 2,
        PRED + "bits_target_addr": case.jal_target >> 1, PRED + "bits_taken": 1,
        OUT + "ftqIdx_value": 4, OUT + "pc": BLOCK, OUT + "ftqOffset": count,
        OUT + "target": case.jal_target, OUT + "attribute_branchType": 2,
        OUT + "canTrain": 1, OUT + "isMisPred": 1, OUT + "taken": 1,
    }.items():
        kill[key] = value
    # PredChecker.wbValid is RegNext(s2_valid), whereas IFU wbValid is
    # RegNext(wbEnable). The former can persist during the first bubble.
    clear[PRED + "valid"] = clear["predChecker.wbValid"] = 1
    rows[-2]["wbEnable"] = 1
    rows[-1].update(wbValid=1, wbInstrCount=27, wbAlignFetchBlock_0_ftqIdx_value=1,
                    wbAlignFetchBlock_0_startVAddr_addr=case.target >> 1)
    return rows


@pytest.mark.parametrize("case", CASES, ids=lambda c: c.name)
@pytest.mark.parametrize("flush_ready", (0, 1))
def test_checked_collision_once_after_queue_update(tmp_path, case, flush_ready):
    assert make_collision(case.seed) == case
    digest, restored = {
        9512: ("d56e7a7c7900e9b815a4f4585b9e53c00beafc651d65817769a29e51766c2ec2", 44),
        9511: ("49fe5a9165f94264f43c2d889f8264281e7368b4db2f36e377790896cbd5c52b", 2),
    }[case.seed]
    assert case.manifest()["program_sha256"] == digest
    base = make_case(case.seed, "attached")
    at = case.jal_pc - BASE
    assert case.image[:at] == base.image[:at] and case.image[at + 4:] == base.image[at + 4:]
    assert base.word(case.jal_pc) == 0x00010001 and case.word(SPLIT_PC) & 3 == 3
    assert case.jal_target != case.target and case.manifest()["redirect_delay"] == 15
    assert case.word(case.jal_target) == 0x00010001
    assert case.word(case.jal_target - 2) & 3 != 3
    rows = _collision_rows(case)
    # With a valid cacheable S1, ready permits s1_fire even on the flush edge.
    rows[5].update(io_toIBuffer_ready=flush_ready, s1_fire=flush_ready)
    proof = check_collision(case, rows)
    assert proof["writeback"]["wb_restore_ptr"] == restored
    sink = _replay(tmp_path, case, rows, repeat=True, paths=_paths(case))
    detail = sink.hit_detail_by_bin_id("BIN-951")
    assert detail["hits"] == 1 and detail["first_cycle"] == rows[-1]["cycle"]
    event, = detail["evidence"]
    assert event["producer"] == "ifu_registered_wb_cleanup_sampler"
    obs = event["observations"]
    assert obs["held_cycles"] == [obs["backend_cycle"]] and obs["raw_at_flush"] == 1
    assert obs["cleanup"]["s1_half_valid"] == 1 and obs["recovery_half_valid"] == 0
    assert obs["writeback"]["cycle"] + 1 == obs["flush_cycle"] == rows[5]["cycle"]
    assert obs["lanes"] == 27 and obs["queue_count"] == 19
    for key, value in proof["writeback"].items():
        assert obs["writeback"][key] == value, key
    assert all(sink.hit_count_by_bin_id(b) == 0 for b in ("BIN-920", "BIN-960"))


@pytest.mark.parametrize("index,key", [
    (1, "cf1_owner_flag"), (2, "s0_fetchBlock_0_ftqIdx_value"),
    (3, "s1_totalEndHalfRvi_bits_data"), (3, "s1_prevIBufEnqPtrDup_dup_0_value"),
    (3, "s1_firstEndIsHalfRvi"), (3, "s1_prevIBufEnqPtrDup_dup_1_value"),
    (4, "redirect"), (4, "redirect_pc"), (4, "redirect_target"), (4, "wbEnable"),
    (4, "backendRedirect_valid"), (4, "ifuResolve_valid"), (4, "s2_wbNotFlush"),
    (4, "s2_prevIBufEnqPtr_value"), (4, "predChecker.mispredIdx_bits"),
    (4, "s2_alignedInstrVec_9_data"), (4, "s2_alignedInstrPcVec_9_addr"),
    (4, "s2_alignedInstrVec_9_endOffset"), (4, "s2_alignedInstrVec_9_blockSel"),
    (4, "s2_alignedInstrVec_9_isCrossBlockInstr"), (4, "io_toIBuffer_bits_enqEnable"),
    (4, "io_toIBuffer_bits_instrs_9"), (4, "io_toIBuffer_bits_isRvc_9"),
    (4, "io_toIBuffer_bits_ftqPtr_9_flag"), (4, "io_toIBuffer_bits_ftqPtr_9_value"),
    (4, "io_toIBuffer_bits_instrEndOffset_9_offset"),
    (4, "io_toIBuffer_ready"), (4, "s2_firstEndHalfRvi_bits_data"),
    (5, "wbValid"), (5, "wbRedirect_valid"), (5, "io_toFtq_wbRedirect_valid"),
    (5, "predChecker.mispredIdxNext_bits"), (5, "predChecker.wbValid"), (5, PRED + "valid"),
    (5, PRED + "bits_target_addr"), (5, PRED + "bits_endOffset"), (5, PRED + "bits_blockSel"),
    (5, PRED + "bits_isCrossBlockInstr"), (5, PRED + "bits_attribute_branchType"),
    (5, PRED + "bits_attribute_rasAction"), (5, PRED + "bits_invalidTaken"),
    (5, OUT + "ftqIdx_flag"), (5, OUT + "ftqIdx_value"), (5, OUT + "pc"), (5, OUT + "target"),
    (5, OUT + "ftqOffset"), (5, OUT + "attribute_branchType"), (5, OUT + "attribute_rasAction"),
    (5, "wbAlignFetchBlock_0_ftqIdx_value"), (5, "wbAlignFetchBlock_0_startVAddr_addr"),
    (5, "wbPrevIBufEnqPtr_value"), (5, "wbInstrCount"), (5, "checkFlushWb_select"),
    (5, "wbFirstEndHalfRvi_valid"), (5, "wbFirstEndHalfRvi_bits_data"),
    (5, "s2_alignedInstrVec_9_blockSel"), (5, "s2_alignedInstrVec_9_isCrossBlockInstr"),
    (5, "s2_firstEndHalfRvi_bits_data"), (5, "s2_fixedInstrValid"),
    (5, "ifuRedirect_valid"), (5, "ifuResolve_valid"),
    (5, "wbTotalEndHalfRvi_bits_pc_addr"), (5, "s1_alignedInstrVec_1_data"),
    (5, "io_fromFtq_redirect_valid"), (5, "backendRedirect_valid"), (5, "redirectReg_valid"),
    (5, "resolveQueue_io_backendRedirectPtr_flag"), (5, "resolveQueue_io_backendRedirectPtr_value"),
    (5, "backendRedirect_bits_ftqOffset"),
    (5, "redirect_1_bits_ftqIdx_flag"), (5, "redirect_1_bits_pc"), (5, "io_toBpu_redirect_bits_target_addr"),
    (5, "s2_wbNotFlush"), (5, "s0_flush"), (5, "s1_flush"), (5, "s2_flush"),
    (5, "ibuf_flush"), (5, "s2_fire"), (5, "io_toIBuffer_valid"),
    (6, "io_fromICache_req_valid"), (6, "s1_valid"), (6, "s2_valid_valid"), (6, "wbValid"),
    (6, "wbEnable"), (6, "s1_prevEndHalfRviInfo_valid"),
    (6, "ifuRedirect_valid"), (6, "ifuResolve_valid"), (6, "s0_prevEndIsHalfRvi"),
    (6, "s1_prevEndHalfRviInfo_bits_pc_addr"), (6, "s1_prevEndHalfRviInfo_bits_data"),
    (6, "s1_prevIBufEnqPtrDup_dup_1_value"), (6, "s1_prevIBufEnqPtrDup_dup_0_value"),
    (7, "s0_fetchBlock_0_ftqIdx_flag"), (7, "s0_fetchBlock_0_startVAddr_addr"),
    (8, "s1_prevEndHalfRviInfo_valid"), (8, "cf7_valid"), (9, "s2_prevEndIsHalfRviInfo_valid"),
    (9, "io_toIBuffer_ready"), (9, "s2_prevIBufEnqPtr_value"), (9, "io_toIBuffer_bits_instrs_0"),
    (9, "io_toIBuffer_bits_ftqPtr_26_flag"), (10, "count"), (10, "cf7_fold"),
    (10, "wbAlignFetchBlock_0_ftqIdx_value"), (10, "decode"), (10, "resuming"),
])
def test_checker_and_native_reject_mutation(tmp_path, index, key):
    case = make_collision(9511)
    rows = _collision_rows(case)
    rows[index][key] ^= 1
    with pytest.raises(AssertionError):
        check_collision(case, rows)
    assert _replay(tmp_path, case, rows, paths=_paths(case)).hit_count_by_bin_id("BIN-951") == 0


@pytest.mark.parametrize("mode", [
    "old_stitch", "wb_wins", "wrong_target_both", "no_flush", "no_wb",
    "wrong_owner_both", "wrong_offset_both", "wrong_attr_both", "wrong_cache_line",
    "gap", "eligible_only", "missing_owner", "missing_half", "missing_priority",
])
def test_incomplete_or_coherently_wrong_proof(tmp_path, mode):
    case = make_collision(9512)
    rows = _collision_rows(case)
    kill = rows[5]
    missing = None
    if mode == "old_stitch":
        rows[8].update(s1_prevEndHalfRviInfo_valid=1, s1_prevEndHalfRviInfo_bits_pc_addr=SPLIT_PC >> 1,
                       s1_prevEndHalfRviInfo_bits_data=case.word(SPLIT_PC) & 0xFFFF,
                       s1_alignedInstrPcVec_0_addr=SPLIT_PC >> 1, s1_alignedInstrVec_0_data=case.word(SPLIT_PC))
    elif mode == "wb_wins":
        kill.update(redirect_1_bits_pc=BLOCK >> 1, redirect_1_bits_ftqIdx_value=4,
                    redirect_1_bits_ftqOffset=1, io_toBpu_redirect_bits_target_addr=case.jal_target >> 1)
        rows[6].update(ifuRedirect_valid=1, ifuResolve_valid=1, s1_prevIBufEnqPtrDup_dup_0_value=44)
    elif mode == "wrong_target_both":
        kill[PRED + "bits_target_addr"] ^= 1
        kill[OUT + "target"] ^= 2
    elif mode == "wrong_owner_both":
        kill["wbAlignFetchBlock_0_ftqIdx_flag"] = kill[OUT + "ftqIdx_flag"] = 1
    elif mode == "wrong_offset_both":
        kill[PRED + "bits_endOffset"] = kill[OUT + "ftqOffset"] = 3
    elif mode == "wrong_attr_both":
        kill[PRED + "bits_attribute_branchType"] = kill[OUT + "attribute_branchType"] = 3
    elif mode == "wrong_cache_line":
        rows[3]["s1_firstICacheData"] ^= 1 << (8 * (case.jal_pc - BLOCK))
    elif mode == "no_flush":
        kill.update(io_fromFtq_redirect_valid=0, s0_flush=0, s1_flush=0, s2_flush=0, ibuf_flush=0)
    elif mode == "no_wb":
        kill.update(wbRedirect_valid=0, io_toFtq_wbRedirect_valid=0)
    elif mode == "gap":
        rows.pop(6)
    elif mode == "eligible_only":
        rows.pop()
    else:
        missing = dict(missing_owner=OUT + "ftqIdx_flag", missing_half="wbFirstEndHalfRvi_valid",
                       missing_priority="s2_wbNotFlush")[mode]
        del kill[missing]
    with pytest.raises((AssertionError, KeyError)) as exc:
        check_collision(case, rows)
    assert isinstance(exc.value, NoTargetWindow) == (mode == "no_wb")
    sink = _replay(tmp_path, case, rows, paths=_paths(case), missing=missing)
    assert sink.hit_count_by_bin_id("BIN-951") == 0


def test_live_wiring_and_missing_checker_probe():
    case = make_collision(9512)
    pins = {aliases(path)[0]: SimpleNamespace(value=0) for path in _paths(case).values()}
    dut = SimpleNamespace(GetInternalSignal=pins.get)
    dut.StepFal = lambda callback: setattr(dut, "sample", callback)
    env = SimpleNamespace(dut=dut)
    samples, paths = [], {}
    attach(env, case, samples, paths, collision_probes(case))
    for edge in _collision_rows(case):
        env.current_cycle = edge["cycle"] - 1
        for key, path in _paths(case).items():
            pins[aliases(path)[0]].value = edge.get(key, 0)
        dut.sample(edge["cycle"])
    assert check_collision(case, samples)["writeback"]["instr_count"] == 1
    assert set(paths) == set(_paths(case).values())
    pins[IFU + "s0_fire"].value = 1
    del pins[IFU + PRED + "bits_target_addr"]
    attach(env, case, [], {}, collision_probes(case))
    with pytest.raises(AssertionError, match="missing physical"):
        dut.sample(env.current_cycle + 1)
