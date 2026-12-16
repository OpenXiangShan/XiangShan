"""Cacheable split-RVI cancellation at two backend redirect phases."""
from __future__ import annotations

from dataclasses import dataclass
from hashlib import sha256
import random

from env.model.golden_trace import GoldenTrace, TraceEntry
from env.support.pc_utils import fold_pc

from .ifu_bin1103 import _auipc_jalr_words, pointer_distance
from .ifu_priority_batch import BASE


SPLIT_PC = BASE + 0xFE
LINE = 64
# Bracket the next-line acceptance seen in the directed reference wave.
DELAYS = {"pending": 14, "attached": 16}
SEEDS = (9201, 9602)


@dataclass(frozen=True)
class Case:
    seed: int
    phase: str
    target: int
    image: bytes

    @property
    def name(self):
        return f"half-{self.seed}-{self.phase}"

    def word(self, pc):
        offset = pc - BASE
        assert 0 <= offset <= len(self.image) - 4
        return int.from_bytes(self.image[offset:offset + 4], "little")

    def trace(self):
        entries = [
            TraceEntry(0, BASE, self.word(BASE), 4),
            TraceEntry(1, BASE + 4, self.word(BASE + 4), 4, "jump_indirect", True, self.target),
        ]
        pc = self.target
        for index in range(2, 130):
            raw = self.word(pc)
            size = 4 if raw & 3 == 3 else 2
            assert size == 4 or raw & 0xFFFF == 1, "only C.NOP may expand to ADDI x0,x0,0"
            entries.append(TraceEntry(index, pc, raw if size == 4 else raw & 0xFFFF, size))
            pc += size
        return GoldenTrace(entries)

    def manifest(self):
        return dict(scenario_id=self.name, seed=self.seed, phase=self.phase,
                    redirect_delay=DELAYS[self.phase], target=hex(self.target),
                    split_pc=hex(SPLIT_PC), split_word=hex(self.word(SPLIT_PC)),
                    program_sha256=sha256(self.image).hexdigest(), canonical_hit_contribution=0)


def make_case(seed: int, phase: str) -> Case:
    if type(seed) is not int or not 0 <= seed < 2**64 or phase not in DELAYS:
        raise ValueError("expected a uint64 seed and pending or attached phase")
    rng = random.Random(seed)
    target = BASE + rng.randrange(16, 29) * LINE
    image = bytearray(b"\x01\x00" * 2048)  # C.NOP
    auipc, jalr = _auipc_jalr_words(BASE, target)
    image[:8] = auipc.to_bytes(4, "little") + jalr.to_bytes(4, "little")

    # Different ADDI destinations distinguish the lower halves. Move the RVI
    # from 0xbe to 0xba to leave no incoming half at 0xc0,
    # preserving the number of complete instructions in both adjacent lines.
    offsets = (0x3E, 0x7E, 0xBA, 0xFE, 0x13E, 0x17E, 0x1BE, 0x1FE)
    for offset, rd in zip(offsets, rng.sample(range(7, 32), len(offsets)), strict=True):
        word = (rng.randrange(1, 2048) << 20) | (rd << 7) | 0x13
        image[offset:offset + 4] = word.to_bytes(4, "little")

    # Recovery begins with either a full RVI or C.NOP then RVI. All are
    # independent of the discarded registers, and fit within one cache line.
    offset = target - BASE + 2 * (seed & 1)
    for rd in range(1, 6):
        word = (rng.randrange(1, 2048) << 20) | (rd << 7) | 0x13
        image[offset:offset + 4] = word.to_bytes(4, "little")
        offset += rng.choice((4, 6, 8))
    return Case(seed, phase, target, bytes(image))


class NoTargetWindow(AssertionError):
    """The required phase was not exercised by this stimulus."""


def _owner(row, prefix):
    flag, value = row[prefix + "_flag"], row[prefix + "_value"]
    assert flag in (0, 1) and 0 <= value < 64, "malformed FTQ pointer"
    return flag, value


def _block(row, stage, pc):
    prefix = f"s{stage}_fetchBlock_"
    assert row[prefix + "0_valid"], f"invalid S{stage} block"
    assert row[prefix + "0_startVAddr_addr"] << 1 == pc, f"S{stage} block PC"
    assert row[prefix + "0_size"] == LINE // 2 and not row[prefix + "1_valid"], "single full line"
    assert not row[prefix + "0_takenCfiOffset_valid"], "unexpected taken prediction"
    return _owner(row, prefix + "0_ftqIdx")


def _cacheable(case, row, pc):
    assert not any(row[key] for key in (
        "s1_icacheMetaIn_0_itlbPbmt", "s1_icacheMetaIn_0_pmpMmio", "s1_icacheMeta_0_exception_value",
    )), "expected clean cacheable S1"
    offset = pc - BASE
    assert row["s1_firstICacheData"] == int.from_bytes(
        case.image[offset:offset + LINE], "little"
    ), "S1 cache line differs from the stimulus"


def _check_redirect(case, rows, index):
    row = rows[index]
    assert (row["redirect_pc"], row["redirect_target"], row["redirect_offset"]) == (
        BASE + 4, case.target, 3,
    ), "redirect PC, target or offset"
    assert (row["control"], row["taken"], row["level"]) == (1, 1, 0), "redirect type"
    owner = _owner(row, "redirect")
    sources = [s for s in rows[:index] if s["decode"] and not s["resuming"]
               and s["cf1_valid"] and s["cf1_instr"] == case.word(BASE + 4)]
    assert len(sources) == 1, "missing or duplicate accepted preamble JALR"
    source = sources[0]
    assert rows[0]["s0_fire"] and _block(rows[0], 0, BASE) == owner, "wrong preamble fetch owner"
    assert _owner(source, "cf1_owner") == owner, "wrong redirect owner"
    assert source["cf0_valid"] and _owner(source, "cf0_owner") == owner
    assert (source["cf0_instr"], source["cf0_offset"], source["cf0_fold"], source["cf0_rvc"]) == (
        case.word(BASE), 1, fold_pc(BASE), 0,
    ), "wrong AUIPC identity"
    assert (source["cf1_offset"], source["cf1_fold"], source["cf1_rvc"]) == (
        3, fold_pc(BASE + 4), 0,
    ), "wrong JALR identity"
    return owner


def _check_old_half(case, rows, flush_index, source_owner):
    line_pc = SPLIT_PC & -LINE
    starts = [i for i, row in enumerate(rows[:flush_index])
              if row["s0_fire"] and row["s0_fetchBlock_0_startVAddr_addr"] << 1 == line_pc]
    if not starts:
        raise NoTargetWindow("redirect preceded the target line")
    assert len(starts) == 1, "duplicate old line"
    start = starts[0]
    assert all(not (s["s0_flush"] or s["s1_flush"] or s["s2_flush"] or s["reset"])
               for s in rows[start:flush_index]), "old window was already cancelled"
    owner = _block(rows[start], 0, line_pc)
    assert 0 < pointer_distance(source_owner, owner) < 64, "old line must be younger than JALR"
    incoming = int(case.word(line_pc - 2) & 3 == 3)
    assert rows[start]["s0_prevEndIsHalfRvi"] == incoming, "wrong incoming half at old S0"
    after_start = rows[start + 1:flush_index]
    for save in after_start:
        assert save["s1_valid"] and _block(save, 1, line_pc) == owner, "lost old S1 owner"
        assert save["s1_prevEndHalfRviInfo_valid"] == incoming, "wrong incoming half at old S1"
        _cacheable(case, save, line_pc)
        if save["s1_fire"]:
            break
    else:
        raise NoTargetWindow("redirect preceded old S1 half save")
    low = case.word(SPLIT_PC) & 0xFFFF
    assert save["s1_totalEndIsHalfRvi"] and save["s1_totalEndHalfRvi_bits_pc_addr"] << 1 == SPLIT_PC
    assert save["s1_totalEndHalfRvi_bits_data"] == low, "wrong saved lower half"
    flush = rows[flush_index]
    assert rows[flush_index - 1]["s0_prevEndIsHalfRvi"], "missing half before redirect"
    assert flush["s0_prevEndIsHalfRvi"], "lost pending half"
    assert flush["s2_valid_valid"] and _block(flush, 2, line_pc) == owner, "old S2 owner"
    assert flush["s2_totalEndHalfRvi_valid"] and flush["s2_totalEndHalfRvi_bits_pc_addr"] << 1 == SPLIT_PC
    assert flush["s2_totalEndHalfRvi_bits_data"] == low, "wrong registered lower half"
    assert flush["s1_prevEndHalfRviInfo_bits_pc_addr"] << 1 == SPLIT_PC
    assert flush["s1_prevEndHalfRviInfo_bits_data"] == low, "stale half before redirect"
    following = [s for s in after_start if s["s0_fire"]]
    attached = case.phase == "attached"
    if bool(following) != attached:
        raise NoTargetWindow("successor acceptance missed requested phase")
    assert flush["s1_prevEndHalfRviInfo_valid"] == int(attached), "wrong half qualifier"
    assert flush["s1_valid"] == int(attached), "wrong S1 occupancy"
    successor = None
    if attached:
        assert len(following) == 1, "extra old successor"
        successor = _block(following[0], 0, SPLIT_PC + 2)
        assert pointer_distance(owner, successor) == 1, "nonadjacent successor"
        for s in rows[start + 1:flush_index + 1]:
            if s["cycle"] <= following[0]["cycle"]:
                continue
            assert s["s1_valid"] and _block(s, 1, SPLIT_PC + 2) == successor, "wrong successor owner"
            _cacheable(case, s, SPLIT_PC + 2)
            lane = s["s1_prevIBufEnqPtrDup_dup_0_value"] & 3
            assert s["s1_prevEndHalfRviInfo_valid"], "missing attached half"
            assert s[f"s1_alignedInstrPcVec_{lane}_addr"] << 1 == SPLIT_PC, "wrong stitched PC"
            assert s[f"s1_alignedInstrVec_{lane}_data"] == case.word(SPLIT_PC), "wrong stitched RVI"
    held = [s for s in after_start if s["cycle"] > save["cycle"]]
    for s in held:
        assert s["s2_valid_valid"] and _block(s, 2, line_pc) == owner, "old hold owner"
        assert not s["s2_useUncacheFetch"] and not s["io_toIBuffer_bits_exceptionType_value"]
        assert s["io_toIBuffer_valid"] and not s["io_toIBuffer_ready"] and not s["s2_fire"], "old delivery"
        assert s["s2_totalEndHalfRvi_valid"] and s["s2_totalEndHalfRvi_bits_data"] == low
        assert s["s2_totalEndHalfRvi_bits_pc_addr"] << 1 == SPLIT_PC
    if attached and not held:
        raise NoTargetWindow("no physical S2 stall before attached flush")
    return dict(old_s0=rows[start]["cycle"], old_owner=owner, save=save["cycle"], low=low,
                successor_owner=successor, incoming_half=incoming,
                following_s0=following[0]["cycle"] if following else None,
                held_cycles=[s["cycle"] for s in held])


def _check_recovery(case, rows, source_owner):
    # rows[0] is the setup phase of the physical flush edge.
    flush = rows[0]
    assert flush["io_fromFtq_redirect_valid"] and flush["ibuf_flush"], "missing paired flush"
    assert flush["s0_flush"] and flush["s1_flush"] and flush["s2_flush"], "partial flush"
    assert not flush["s0_fire"] and not flush["io_toIBuffer_valid"] and not flush["s2_fire"]
    assert len(rows) > 1 and rows[1]["count"] == 0, "missing post-flush empty queue"
    first = next((i for i, s in enumerate(rows[1:], 1) if s["s0_fire"]), None)
    assert first is not None, "truncated before recovery S0"
    for s in rows[1:first + 1]:
        assert not any(s[key] for key in (
            "s1_valid", "s2_valid_valid", "io_toIBuffer_valid", "s0_prevEndIsHalfRvi",
            "s1_prevEndHalfRviInfo_bits_pc_addr", "s1_prevEndHalfRviInfo_bits_data",
            "s1_prevIBufEnqPtrDup_dup_0_value",
        )), "stale transaction or half payload after flush"
        # Ifu.scala updates this raw bit only on s0_fire. It can be high
        # during an invalid S1 bubble. Keep it observable for the literal bin.
        assert s["s1_prevEndHalfRviInfo_valid"] == flush["s1_prevEndHalfRviInfo_valid"], "half latch"
    recovered = _block(rows[first], 0, case.target)
    assert pointer_distance(source_owner, recovered) == 1, "wrong recovery FTQ"
    assert first + 2 < len(rows), "truncated recovery pipeline"
    for s in rows[1:first + 3]:
        assert not s["count"], "stale IBuffer entry before recovery"
        assert not any(s[f"cf{i}_valid"] for i in range(8)), "stale backend output"
        assert not (s["s0_flush"] or s["s1_flush"] or s["s2_flush"]), "second cancellation"
    s1 = rows[first + 1]
    assert s1["s1_valid"] and s1["s1_fire"] and not s1["s1_prevEndHalfRviInfo_valid"], "stale half in S1"
    assert not s1["s2_valid_valid"] and not s1["io_toIBuffer_valid"], "premature delivery"
    assert _block(s1, 1, case.target) == recovered, "recovery S1 owner"
    _cacheable(case, s1, case.target)
    delivery = rows[first + 2]
    assert delivery["s2_valid_valid"] and not delivery["s2_prevEndIsHalfRviInfo_valid"], "stale half in S2"
    assert _block(delivery, 2, case.target) == recovered, "recovery S2 owner"
    assert delivery["s2_fire"] and delivery["io_toIBuffer_valid"] and delivery["io_toIBuffer_ready"]
    assert not delivery["s2_useUncacheFetch"] and not delivery["io_toIBuffer_bits_exceptionType_value"]
    assert not delivery["io_toIBuffer_bits_exceptionMask"], "unexpected recovery exception"
    expected = [e for e in case.trace().entries[2:] if e.pc < case.target + LINE]
    mask = (1 << len(expected)) - 1
    assert delivery["io_toIBuffer_bits_valid"] == delivery["io_toIBuffer_bits_enqEnable"] == mask
    for lane, entry in enumerate(expected):
        output = "io_toIBuffer_bits_"
        assert _owner(delivery, output + f"ftqPtr_{lane}") == recovered, "wrong recovery lane owner"
        assert delivery[f"s2_alignedInstrPcVec_{lane}_addr"] << 1 == entry.pc, "wrong recovery lane PC"
        rvc = entry.size == 2
        assert delivery[output + f"isRvc_{lane}"] == rvc
        assert delivery[output + f"instrs_{lane}"] == (0x13 if rvc else entry.instr), "wrong recovered instruction"
        assert delivery[output + f"instrEndOffset_{lane}_offset"] == (entry.pc + entry.size - case.target) // 2 - 1
    assert first + 3 < len(rows), "truncated after IBuffer offer"
    accepted = rows[first + 3]
    assert accepted["count"] == len(expected) - 8, "missing IBuffer queue update"
    assert accepted["decode"] and not accepted["resuming"], "backend did not consume recovery"
    for lane, entry in enumerate(expected[:8]):
        prefix = f"cf{lane}_"
        assert accepted[prefix + "valid"] and _owner(accepted, prefix + "owner") == recovered
        assert accepted[prefix + "instr"] == (0x13 if entry.size == 2 else entry.instr)
        assert accepted[prefix + "rvc"] == (entry.size == 2)
        assert accepted[prefix + "fold"] == fold_pc(entry.pc), "wrong backend PC"
        assert accepted[prefix + "offset"] == (entry.pc + entry.size - case.target) // 2 - 1
    return dict(recovery_owner=recovered, recovery_s0=rows[first]["cycle"],
                enqueue=delivery["cycle"], lanes=len(expected), backend=accepted["cycle"],
                post_flush_half_valid=rows[1]["s1_prevEndHalfRviInfo_valid"])


def _redirect_window(case, rows):
    """Locate the accepted backend redirect and its paired physical flush."""
    assert rows and all(b["cycle"] == a["cycle"] + 1 for a, b in zip(rows, rows[1:])), "edge gap"
    redirects = [i for i, s in enumerate(rows) if s["redirect"]]
    if not redirects:
        raise NoTargetWindow("no backend redirect")
    assert len(redirects) == 1, "duplicate redirect"
    index = redirects[0]
    source = _check_redirect(case, rows, index)
    assert index + 1 < len(rows), "truncated at backend redirect"
    flush_index = index + 1
    assert [i for i, s in enumerate(rows) if s["io_fromFtq_redirect_valid"] or s["ibuf_flush"]] == [flush_index]
    for s in rows:
        assert s["s0_fire"] == (s["io_fromICache_req_valid"] and s["io_fromICache_req_ready"] and not s["s0_flush"])
        assert s["s2_fire"] == (s["io_toIBuffer_valid"] and s["io_toIBuffer_ready"])
    return index, flush_index, source


def check_edges(case, rows):
    """Grade consecutive settled low samples paired with completed rising edges."""
    index, flush_index, source = _redirect_window(case, rows)
    for s in rows[index:]:
        assert not s["reset"] and not s["wbRedirect_valid"] and not s["io_toFtq_wbRedirect_valid"]
    old = _check_old_half(case, rows, flush_index, source)
    new = _check_recovery(case, rows[flush_index:], source)
    return dict(source_owner=source, redirect=rows[index]["cycle"], flush=rows[flush_index]["cycle"],
                **old, **new)
