"""Physical-edge contracts for cacheable half-RVI redirects, without a DUT."""
from types import SimpleNamespace

import pytest

from env.support.pc_utils import fold_pc

from .ifu_half_redirect import BASE, LINE, SPLIT_PC, NoTargetWindow, check_edges, make_case
from .test_ifu_half_redirect_dut import CASES, IFU, LANES, PROBES, aliases, attach


def _block(row, stage, pc, owner):
    prefix = f"s{stage}_fetchBlock_0_"
    row[prefix + "valid"] = 1
    row[prefix + "startVAddr_addr"] = pc >> 1
    row[prefix + "size"] = 32
    row[prefix + "ftqIdx_value"] = owner
    if stage == 0:
        row.update(s0_fire=1, io_fromICache_req_valid=1, io_fromICache_req_ready=1)


def _backend(row, lane, pc, word, rvc, offset, owner):
    prefix = f"cf{lane}_"
    row[prefix + "valid"] = 1
    row[prefix + "owner_value"] = owner
    row[prefix + "offset"] = offset
    row[prefix + "fold"] = fold_pc(pc)
    row[prefix + "instr"] = word
    row[prefix + "rvc"] = rvc


def _edges(case):
    rows = []

    def edge(**values):
        row = dict.fromkeys(PROBES, 0)
        row.update(decode=1, cycle=100 + len(rows), **values)
        rows.append(row)
        return row

    def line(pc):
        return int.from_bytes(case.image[pc - BASE:pc - BASE + LINE], "little")

    _block(edge(), 0, BASE, 0)
    source = edge()
    _backend(source, 0, BASE, case.word(BASE), 0, 1, 0)
    _backend(source, 1, BASE + 4, case.word(BASE + 4), 0, 3, 0)
    old_pc = BASE + 0xC0
    _block(edge(), 0, old_pc, 4)
    low = case.word(SPLIT_PC) & 0xFFFF
    save = edge(s1_valid=1, s1_fire=1, s0_prevEndIsHalfRvi=1, s1_firstICacheData=line(old_pc),
                s1_totalEndIsHalfRvi=1, s1_totalEndHalfRvi_bits_pc_addr=SPLIT_PC >> 1,
                s1_totalEndHalfRvi_bits_data=low)
    _block(save, 1, old_pc, 4)
    old = dict(s2_valid_valid=1, s0_prevEndIsHalfRvi=1, s2_totalEndHalfRvi_valid=1,
               s2_totalEndHalfRvi_bits_pc_addr=SPLIT_PC >> 1, s2_totalEndHalfRvi_bits_data=low,
               s1_prevEndHalfRviInfo_bits_pc_addr=SPLIT_PC >> 1, s1_prevEndHalfRviInfo_bits_data=low)
    _block(old, 2, old_pc, 4)
    attached = int(case.phase == "attached")
    if attached:
        _block(edge(**old, io_toIBuffer_valid=1), 0, SPLIT_PC + 2, 5)
        old.update(s1_valid=1, s1_prevEndHalfRviInfo_valid=1, s1_firstICacheData=line(SPLIT_PC + 2),
                   s1_prevIBufEnqPtrDup_dup_0_value=6, s1_alignedInstrPcVec_2_addr=SPLIT_PC >> 1,
                   s1_alignedInstrVec_2_data=case.word(SPLIT_PC))
        _block(old, 1, SPLIT_PC + 2, 5)
        edge(**old, io_toIBuffer_valid=1)
    rows[-1].update(redirect=1, control=1, taken=1, redirect_pc=BASE + 4,
                    redirect_target=case.target, redirect_offset=3)
    edge(**old, io_fromFtq_redirect_valid=1, ibuf_flush=1, s0_flush=1, s1_flush=1, s2_flush=1)
    edge(s1_prevEndHalfRviInfo_valid=attached)
    _block(edge(s1_prevEndHalfRviInfo_valid=attached), 0, case.target, 1)
    _block(edge(s1_valid=1, s1_fire=1, s1_firstICacheData=line(case.target)), 1, case.target, 1)
    delivery = edge(s2_valid_valid=1, s2_fire=1, io_toIBuffer_valid=1, io_toIBuffer_ready=1,
                    io_toIBuffer_bits_valid=(1 << 27) - 1, io_toIBuffer_bits_enqEnable=(1 << 27) - 1)
    delivery.update(dict.fromkeys(LANES, 0))
    _block(delivery, 2, case.target, 1)
    backend = edge(count=19)
    pc = case.target
    for lane in range(27):
        raw = case.word(pc)
        rvc = int(raw & 0xFFFF == 1)
        instruction = 0x13 if rvc else raw
        next_pc = pc + (2 if rvc else 4)
        offset = (next_pc - case.target) // 2 - 1
        delivery[f"s2_alignedInstrPcVec_{lane}_addr"] = pc >> 1
        delivery[f"io_toIBuffer_bits_instrs_{lane}"] = instruction
        delivery[f"io_toIBuffer_bits_ftqPtr_{lane}_value"] = 1
        delivery[f"io_toIBuffer_bits_isRvc_{lane}"] = rvc
        delivery[f"io_toIBuffer_bits_instrEndOffset_{lane}_offset"] = offset
        if lane < 8:
            _backend(backend, lane, pc, instruction, rvc, offset, 1)
        pc = next_pc
    assert pc == case.target + LINE
    return rows


@pytest.mark.parametrize("case", CASES, ids=lambda case: case.name)
def test_reproducible_image_and_phase(case):
    digest = {
        9201: "89dd5b0ba257af4d5eed086e30a2a92f53f9029914febbcfd080bd9b52a33638",
        9602: "308d140c7b2ed99ea57112757009d4522f7abaab5d6b2e7adb4a79a49307bbc9",
    }
    assert case.manifest()["program_sha256"] == digest[case.seed]
    assert case.image == make_case(case.seed, "pending").image
    assert case.word(BASE) == 0x317 and case.word(BASE + 4) & 0xFFFFF == 0x30067
    assert BASE + (case.word(BASE + 4) >> 20) == case.target
    assert case.word(BASE + 0xBE) & 0xFFFF == 1
    halves = [case.word(BASE + offset) & 0xFFFF for offset in (0x3E, 0x7E, 0xFE, 0x13E)]
    assert len(set(halves)) == 4 and all(value & 3 == 3 for value in halves)
    assert case.trace().entries[2].size == (2 if case.seed == 9201 else 4)
    proof = check_edges(case, _edges(case))
    assert proof["lanes"] == 27 and proof["old_owner"] == (0, 4)
    assert proof["post_flush_half_valid"] == int(case.phase == "attached")
    assert len(proof["held_cycles"]) == (2 if case.phase == "attached" else 0)


@pytest.mark.parametrize("seed,phase", [(-1, "pending"), (2**64, "pending"), (True, "attached"), (0, "late")])
def test_invalid_parameters(seed, phase):
    with pytest.raises(ValueError):
        make_case(seed, phase)


@pytest.mark.parametrize("index,key", [
    (0, "s0_fetchBlock_0_ftqIdx_flag"), (4, "s2_useUncacheFetch"), (-3, "count"),
    (1, "cf1_owner_flag"), (1, "cf0_instr"), (2, "s0_prevEndIsHalfRvi"),
    (3, "s1_fetchBlock_0_valid"), (3, "s1_fetchBlock_0_ftqIdx_value"), (3, "s1_totalEndHalfRvi_bits_data"),
    (3, "s1_firstICacheData"), (3, "s1_icacheMetaIn_0_pmpMmio"),
    (4, "s2_totalEndHalfRvi_bits_pc_addr"), (4, "io_toIBuffer_valid"),
    (4, "s0_fetchBlock_0_ftqIdx_flag"), (5, "redirect_target"), (5, "control"),
    (5, "s1_alignedInstrVec_2_data"), (5, "s1_alignedInstrPcVec_2_addr"),
    (6, "ibuf_flush"), (6, "io_fromFtq_redirect_valid"), (6, "s1_flush"), (6, "wbRedirect_valid"),
    (6, "s1_prevEndHalfRviInfo_bits_data"), (6, "s2_fetchBlock_0_ftqIdx_flag"),
    (7, "s1_prevEndHalfRviInfo_valid"), (7, "s1_prevEndHalfRviInfo_bits_pc_addr"),
    (7, "s1_prevIBufEnqPtrDup_dup_0_value"), (7, "s0_prevEndIsHalfRvi"),
    (7, "cf7_valid"), (7, "redirect"), (7, "reset"), (7, "cycle"),
    (-4, "s0_fetchBlock_0_startVAddr_addr"), (-4, "s0_fetchBlock_0_ftqIdx_flag"),
    (-3, "s1_prevEndHalfRviInfo_valid"), (-3, "s1_firstICacheData"),
    (-2, "s2_prevEndIsHalfRviInfo_valid"), (-2, "io_toIBuffer_ready"),
    (-2, "io_toIBuffer_bits_exceptionMask"), (-2, "io_toIBuffer_bits_enqEnable"),
    (-2, "io_toIBuffer_bits_ftqPtr_26_flag"), (-2, "s2_alignedInstrPcVec_20_addr"),
    (-2, "io_toIBuffer_bits_instrs_12"), (-2, "io_toIBuffer_bits_instrEndOffset_26_offset"),
    (-1, "count"), (-1, "decode"), (-1, "cf7_owner_value"), (-1, "cf6_fold"),
])
def test_corruption_is_not_a_missed_window(index, key):
    case = make_case(9201, "attached")
    rows = _edges(case)
    rows[index][key] ^= 1
    with pytest.raises(AssertionError) as error:
        check_edges(case, rows)
    assert not isinstance(error.value, NoTargetWindow)


def test_wrong_phase_and_truncation_are_distinct():
    case = make_case(9602, "pending")
    rows = _edges(case)
    with pytest.raises(NoTargetWindow, match="phase"):
        check_edges(make_case(case.seed, "attached"), rows)
    for stop in range(4, len(rows)):
        with pytest.raises(AssertionError) as error:
            check_edges(case, rows[:stop])
        assert not isinstance(error.value, NoTargetWindow)
    rows[5]["s1_prevEndHalfRviInfo_valid"] = 1
    with pytest.raises(AssertionError, match="half latch"):
        check_edges(case, rows)


def test_live_picker_dictionary_and_missing_pin():
    case = make_case(9602, "attached")
    pins = {}
    dut = SimpleNamespace(GetInternalSignal=pins.get)
    dut.StepFal = lambda callback: setattr(dut, "sample", callback)
    env = SimpleNamespace(dut=dut)
    targets = {**PROBES, **{stem: IFU + stem for stem in LANES}}
    for path in targets.values():
        pins[aliases(path)[0]] = SimpleNamespace(value=0)
    samples, paths = [], {}
    attach(env, case, samples, paths)
    for edge in _edges(case):
        env.current_cycle = edge["cycle"] - 1
        for key, path in targets.items():
            pins[aliases(path)[0]].value = edge.get(key, 0)
        dut.sample(edge["cycle"])
    assert check_edges(case, samples)["lanes"] == 27
    assert paths[IFU + "reset"] == "Frontend_top.Frontend._resetGen_o_reset"
    assert paths.keys() == set(targets.values())
    del pins[IFU + "s1_firstICacheData"]
    pins[IFU + "s0_fire"].value = 1
    attach(env, case, [], {})
    with pytest.raises(AssertionError, match="missing physical half-RVI probe"):
        dut.sample(env.current_cycle + 1)
