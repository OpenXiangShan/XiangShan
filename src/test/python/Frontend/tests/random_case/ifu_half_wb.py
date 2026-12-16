"""One live half, a younger registered cold JAL and an older backend JALR."""
from __future__ import annotations

from dataclasses import dataclass
import random

from tests.py.support.instructions import encode_jal_x0

from .ifu_half_redirect import (
    BASE, LINE, SPLIT_PC, Case, NoTargetWindow, _check_old_half, _check_recovery,
    _owner, _redirect_window, make_case,
)

BLOCK = SPLIT_PC & -LINE
DELAY = 15
SEEDS = (9512, 9511)
PRED = "predChecker.io_resp_stage2Out_checkerRedirect_"
OUT = "io_toFtq_wbRedirect_bits_"


@dataclass(frozen=True)
class Collision(Case):
    jal_pc: int
    jal_target: int

    @property
    def name(self):
        return f"half-wb-{self.seed}"

    @property
    def prefix_count(self):
        return (self.jal_pc - BLOCK) // 2

    def manifest(self):
        return {
            **super().manifest(), "redirect_delay": DELAY, "block_pc": hex(BLOCK),
            "jal_pc": hex(self.jal_pc), "jal_target": hex(self.jal_target),
            "jal_word": hex(self.word(self.jal_pc)), "end_offset": self.prefix_count + 1,
            "wb_instr_count": self.prefix_count + 1, "invalid_taken": 0,
        }


def make_collision(seed):
    base = make_case(seed, "attached")
    rng = random.Random(seed)
    # Replace exactly two C.NOPs. Keep the speculative split at 0xfe
    # and vary the remasked count independently of the recovery packet.
    pc = BLOCK + 2 * rng.choice((0, 6))
    # Line 8 begins with the upper half of the RVI at 0x1fe. Use only
    # standalone C.NOP entries between that split and the recovery region.
    target = BASE + LINE * rng.randrange(9, 16)
    image = bytearray(base.image)
    image[pc - BASE:pc - BASE + 4] = encode_jal_x0(target - pc).to_bytes(4, "little")
    return Collision(seed, base.phase, base.target, bytes(image), pc, target)


def _expect(row, prefix, **fields):
    for key, expected in fields.items():
        name = prefix + key
        assert row[name] == expected, (row["cycle"], name, row[name], expected)


def _registered_block(row, owner, pc, ptr, count):
    _expect(row, "wb", Valid=1, PrevIBufEnqPtr_value=ptr, InstrCount=count)
    _expect(row, "wbAlignFetchBlock_0_", ftqIdx_flag=owner[0], ftqIdx_value=owner[1],
            startVAddr_addr=pc >> 1)


def _check_registration(case, saved, request, flush, old):
    owner = old["old_owner"]
    ptr = saved["s1_prevIBufEnqPtrDup_dup_0_value"]
    assert 0 <= ptr < 48
    first = ptr & 3
    slot = first + case.prefix_count
    count = case.prefix_count + 1
    offset = (case.jal_pc + 4 - BLOCK) // 2 - 1
    assert (ptr + count) % 48, "WB pointer restore must differ from backend clear"
    assert old["held_cycles"] == [request["cycle"]] and old["following_s0"] == request["cycle"]
    assert old["save"] + 1 == request["cycle"] and not old["incoming_half"]
    _expect(saved, "", s1_firstEndIsHalfRvi=1, s1_prevIBufEnqPtrDup_dup_1_value=ptr)
    _expect(request, "", wbEnable=1, wbValid=0, s2_wbNotFlush=0, s1_fire=0)
    _expect(request, "predChecker.", mispredIdx_valid=1, mispredIdx_bits=slot)
    output = "io_toIBuffer_bits_"
    assert _owner(request, output + f"ftqPtr_{slot}") == owner
    assert request[output + f"instrs_{slot}"] == case.word(case.jal_pc)
    assert request[output + f"isRvc_{slot}"] == 0
    assert request[output + f"instrEndOffset_{slot}_offset"] == offset
    # One full-width JAL replaces two C.NOPs and the final half is incomplete.
    full_count = LINE // 2 - 2
    valid_mask = ((1 << full_count) - 1) << first
    remask = ((1 << count) - 1) << first
    for row in (request, flush):
        _expect(row, "", s2_prevIBufEnqPtr_value=ptr, s2_prevEndIsHalfRviInfo_valid=0,
                s2_fixedInstrValid=remask, io_toIBuffer_bits_enqEnable=remask,
                io_toIBuffer_bits_valid=valid_mask, io_toIBuffer_bits_exceptionMask=0)
        _expect(row, f"s2_alignedInstrVec_{slot}_", valid=1, data=case.word(case.jal_pc), isRvc=0,
                isPredTaken=0, invalidTaken=0, blockSel=0, isCrossBlockInstr=0, endOffset=offset)
        assert row[f"s2_alignedInstrPcVec_{slot}_addr"] << 1 == case.jal_pc, "JAL lane PC"
        assert _owner(row, "s2_fetchBlock_0_ftqIdx") == owner
        for dup in range(2):
            assert row[f"s1_prevIBufEnqPtrDup_dup_{dup}_value"] == (ptr + full_count) % 48
        for which in ("first", "total"):
            _expect(row, f"s2_{which}EndHalfRvi_", valid=1, bits_pc_addr=SPLIT_PC >> 1, bits_data=old["low"])
    _registered_block(flush, owner, BLOCK, ptr, count)
    for which in ("First", "Total"):
        _expect(flush, f"wb{which}EndHalfRvi_", valid=1, bits_pc_addr=SPLIT_PC >> 1, bits_data=old["low"])
    # Flush blocks S2 validity and delivery even when S1 fires into a ready pipeline.
    _expect(flush, "", wbEnable=0, s2_wbNotFlush=1, checkFlushWb_select=0, s0_flushFromBpu=0,
            s2_useUncacheFetch=0, s0_flush=1, s1_flush=1, s2_flush=1,
            s2_fire=0, io_toIBuffer_valid=0)
    _expect(flush, "predChecker.", wbValid=1, mispredIdxNext_valid=1, mispredIdxNext_bits=slot,
            fixedIsJumpNext=1)
    _expect(flush, PRED, valid=1, bits_invalidTaken=0, bits_notCfiTaken=0, bits_blockSel=0,
            bits_isCrossBlockInstr=0, bits_target_addr=case.jal_target >> 1, bits_endOffset=offset,
            bits_taken=1, bits_isRVC=0, bits_attribute_branchType=2, bits_attribute_rasAction=0)
    _expect(flush, OUT, ftqIdx_flag=owner[0], ftqIdx_value=owner[1], pc=BLOCK,
            target=case.jal_target, ftqOffset=offset, attribute_branchType=2, attribute_rasAction=0,
            canTrain=1, isMisPred=1, taken=1, isRVC=0)
    # The internal redirect has no second PC/owner bus. Its valid, ptr,
    # count and raw-selected half all originate at this same wbEnable.
    return dict(slot=slot, pc=case.jal_pc, instruction=case.word(case.jal_pc),
                block_pc=BLOCK, owner=owner, target=case.jal_target,
                end_offset=offset, attribute=(2, 0), block_sel=0, cross=0, prev_ptr=ptr,
                speculative_ptr=(ptr + full_count) % 48, valid_mask=valid_mask, enq_enable=remask,
                instr_count=count, wb_restore_ptr=(ptr + count) % 48, half_pc=SPLIT_PC,
                half_data=old["low"], selected_half_valid=1, wb_half_valid=0)


def check_collision(case, rows):
    request_index, index, source = _redirect_window(case, rows)
    request, flush = rows[request_index], rows[index]
    if not flush["wbRedirect_valid"] and not flush["io_toFtq_wbRedirect_valid"]:
        raise NoTargetWindow("no registered WB on the backend flush edge")
    for i, row in enumerate(rows[request_index:], request_index):
        _expect(row, "", reset=0, uncacheRedirect_valid=0, wbRedirect_valid=int(i == index),
                io_toFtq_wbRedirect_valid=int(i == index), backendRedirect_valid=int(i == index),
                ifuRedirect_valid=0, ifuResolve_valid=0, redirect_1_valid=int(i == index))
    old = _check_old_half(case, rows, index, source)
    assert request_index > 0 and old["successor_owner"] is not None
    wb = _check_registration(case, rows[request_index - 1], request, flush, old)
    assert case.target != wb["target"]
    _expect(flush, "", aheadIdxMatch=0, redirectReg_valid=1,
            io_toBpu_redirect_bits_target_addr=case.target >> 1)
    _expect(flush, "redirectReg_bits_", ftqIdx_flag=source[0], ftqIdx_value=source[1], ftqOffset=3,
            pc=BASE + 4, target=case.target, debugIsCtrl=1, taken=1, level=0)
    assert _owner(flush, "resolveQueue_io_backendRedirectPtr") == source
    assert flush["backendRedirect_bits_ftqOffset"] == 3
    _expect(flush, "redirect_1_bits_", ftqIdx_flag=source[0], ftqIdx_value=source[1],
            ftqOffset=3, pc=(BASE + 4) >> 1)
    new = _check_recovery(case, rows[index:], source)
    # S0 valid is the combinational ICache request. Raw S1 half valid
    # is s0_fire-enabled and is allowed during an empty bubble only.
    _expect(rows[index + 1], "", io_fromICache_req_valid=0, s0_fire=0, s1_fire=0)
    for row in rows[index + 1:]:
        if row["cycle"] < new["enqueue"]:
            _expect(row, "", wbEnable=0, s1_prevIBufEnqPtrDup_dup_1_value=0, s1_prevIBufEnqPtrDup_dup_0_value=0,
                    s1_prevEndHalfRviInfo_bits_pc_addr=0, s1_prevEndHalfRviInfo_bits_data=0)
        if row["cycle"] <= new["enqueue"]:
            assert row["wbValid"] == 0, "old WB survived cancellation"
        if row["cycle"] == new["enqueue"]:
            _expect(row, "", wbEnable=1, s2_prevIBufEnqPtr_value=0)
        if row["cycle"] == new["backend"]:
            _registered_block(row, new["recovery_owner"], case.target, 0, new["lanes"])
    return dict(source_owner=source, redirect=request["cycle"], flush=flush["cycle"],
                writeback=wb, **old, **new)
