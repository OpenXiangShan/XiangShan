"""Check Frontend exception ownership through bank alignment, stalls and wrap."""

import hashlib
import json
import os
from pathlib import Path

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.support import record_scenario, scenario_rng
from tests.py.icache.directed_dut.support import make_program_init_config
from tests.py.support.cfvec import iter_valid_cfvec_slots, read_cfvec_exception_bits
from tests.py.support.dut_support import read_dut_signal

_WIDTH, _DEPTH = 8, 48
_NEXT = 0x0040006F  # JAL x0,+4 ends a cold fetch without changing the PC sequence.


def _program(rng, base):
    """Fit three cold blocks per line and vary both bank and exception position."""
    data, program, blocks = bytearray(), [], []
    boundary = [(bank, pos) for bank in range(4) for pos in (7, 8)]
    rng.shuffle(boundary)
    starts = [1, 2, 3] + list(range(4))
    rng.shuffle(starts)
    # Follow the single-fault boundaries with two distinct priorities.
    # Keep a clean eight-wide input between exception-bearing batches.
    starts.append(rng.randrange(4))
    for mode in ("split", "queued"):
        boundary.append((rng.randrange(4), mode))
        starts.append(rng.randrange(4))
    for (bank, pos), next_bank in zip(boundary, starts, strict=True):
        # The short prefix selects the bank. Eight instructions preserve it.
        # The wide suffix chooses the next line's bank, even across a wrap.
        short = 4 + (bank - len(program)) % 4
        wide = 10 + (next_bank - bank - 10) % 4
        if pos == "queued" and wide == 10:
            wide += 4
        count = short + _WIDTH + wide
        ends = {short - 1, short + _WIDTH - 1, count - 1}
        tail = short + _WIDTH
        if pos in ("split", "queued"):
            older = rng.randrange(_WIDTH) if pos == "split" else _WIDTH
            younger = rng.randrange(max(older + 1, _WIDTH), wide - 1)
            faults = {tail + older, tail + younger}
        else:
            faults = {short + i for i in rng.sample(range(7), 2)}
            faults.add(tail + pos)
        # Each 32-bit instruction adds two bytes to an all-16-bit layout.
        choices = sorted(set(range(count)) - ends - faults)
        rvi = ends | set(rng.sample(choices, 32 - count - len(ends)))
        for start, size, hold in ((0, short, 0), (short, _WIDTH, 0),
                                  (short + _WIDTH, wide, rng.randint(1, 5))):
            blocks.append(dict(start=len(program), size=size, stall=hold))
            for i in range(start, start + size):
                if i in faults:
                    # 0x0000 is illegal. Its expanded data is unspecified,
                    # but even this payload must survive IBuffer unchanged.
                    raw, instr = 0, None
                elif i in ends:
                    raw = instr = _NEXT
                else:
                    rd = rng.randint(1, 31)
                    imm = rng.randint(1, 2047 if i in rvi else 31)
                    instr = (imm << 20) | (rd << 15) | (rd << 7) | 0x13
                    raw = instr if i in rvi else (rd << 7) | (imm << 2) | 1
                program.append((base + len(data), instr, i not in rvi))
                data.extend(raw.to_bytes(4 if i in rvi else 2, "little"))
        assert len(data) % 64 == 0 and len(program) % 4 == next_bank
    # Allow speculative reads past the last repair.
    return bytes(data) + b"\x01\x00" * 512, program, blocks


def _input(env, ib, program, block):
    start, count = block["start"], block["size"]
    bank = start % 4
    lanes = ((1 << count) - 1) << bank
    assert ib("io_in_bits_enqEnable") == lanes and ib("io_in_bits_valid") & lanes == lanes, block
    assert ib("enqPtrDup_2_value") % 4 == bank, block
    mask, items = 0, []
    for j in range(count):
        i = bank + j
        pc, instr, compressed = program[start + j]
        actual_pc = read_dut_signal(env, f"inner_ifu.s2_alignedInstrPcVec_{i}_addr", required=True) << 1
        bits = ib(f"io_in_bits_instrs_{i}")
        assert actual_pc == pc and ib(f"io_in_bits_isRvc_{i}") == compressed, (block, i, pc, actual_pc)
        # Every direct slot has its own marker. Beyond that window,
        # the queue records only the first fault of the entire batch.
        mark = instr is None and (j < _WIDTH or not mask)
        if instr is None:
            mask |= 1 << i
        else:
            assert bits == instr, (block, i, bits, instr)
        items.append((pc, bits, compressed, ib(f"io_in_bits_ftqPtr_{i}_flag"),
                      ib(f"io_in_bits_ftqPtr_{i}_value"), ib(f"io_in_bits_instrEndOffset_{i}_offset"),
                      (2,) if mark else ()))
    assert ib("io_in_bits_exceptionMask") == mask, (block, mask)
    assert ib("io_in_bits_exceptionType_value") == (4 if mask else 0), block
    direct = sum(ib(f"bypassExceptionMask_{i}") << i for i in range(_WIDTH))
    assert direct == ((mask >> bank) & 0xff), (block, mask, direct)
    return items


def _output(env):
    port = env.backend_cfvec_if
    result = []
    for i in iter_valid_cfvec_slots(port):
        assert i == len(result), (env.current_cycle, i)
        assert not int(port.cfvec_cross_page_ipf_fix[i].value)
        assert not int(port.cfvec_backend_exception[i].value)
        result.append((env.observed_cfvec_pc(i), int(port.cfvec_instr[i].value),
                       bool(port.cfvec_is_rvc[i].value), int(port.cfvec_ftq_ptr_flag[i].value),
                       int(port.cfvec_ftq_ptr_value[i].value), int(port.cfvec_ftq_offset[i].value),
                       read_cfvec_exception_bits(port, i)))
    return result


def _exercise(env, program, blocks, trace):
    def ib(name):
        return read_dut_signal(env, "inner_ibuffer." + name, required=True)

    received, visible, sample = [], [], {}
    block_index = consumed = presented = 0
    release = None
    blocked_through = -1

    def drive(cycle, active):
        nonlocal release
        # This drive reaches decode one transfer after the current IFU offer.
        if release is not None:
            if cycle == release:
                active.backend_model.set_can_accept(1)
                release = None
        elif (block_index < len(blocks) and blocks[block_index]["stall"]
              and ib("io_in_valid") and ib("io_in_ready")):
            active.backend_model.set_can_accept(0)
            release = cycle + blocks[block_index]["stall"]

    def sample_input(cycle):
        # Pair the settled controls with the *following* registered output.
        sample.clear()
        try:
            fire = bool(ib("io_in_valid") and ib("io_in_ready"))
            sample.update(cycle=int(cycle), fire=fire, accept=bool(ib("io_fromBackend_decodeCanAccept")),
                          bypass=bool(ib("useBypass")), queued=ib("numValid"), moved=ib("numOut"),
                          first=ib("firstException_valid"), index=ib("firstExceptionIdx_value"),
                          flag=ib("firstExceptionIdx_flag"), kind=ib("firstException_bits_exceptionType_value"))
            assert not ib("io_flush") and not ib("io_fromBackend_resumingVType"), sample
            for ptr, seq in (("enqPtrDup_0", len(received)), ("deqPtrVec_0", presented)):
                assert ib(ptr + "_value") == seq % _DEPTH and ib(ptr + "_flag") == (seq // _DEPTH) % 2
            if fire:
                assert block_index < len(blocks), sample
                sample["items"] = _input(env, ib, program, blocks[block_index])
        except Exception as exc:
            sample["error"] = exc

    env.register_pre_drive_cycle_observer(drive)
    env.dut.StepFal(sample_input)
    for _ in range(1800):
        env.step(1)
        if "error" in sample:
            raise sample["error"]
        assert sample["cycle"] == env.current_cycle, sample
        row = dict(sample, consumed=consumed, presented=presented, visible=visible)
        trace.append(row)
        assert row["accept"] == (env.current_cycle > blocked_through), row
        assert row["queued"] == len(received) - presented, row
        # Outstanding faults are indexed by program order, never by a DUT
        # priority encoder. Only a single pending record may own a tail.
        pending = [i for i in range(presented, len(received)) if received[i][-1]]
        assert row["first"] == len(pending), (row, pending)
        if pending:
            assert row["kind"] == 4 and row["index"] == pending[0] % _DEPTH, row
            assert row["flag"] == (pending[0] // _DEPTH) % 2, row
        if row["accept"]:
            consumed += len(visible)
        if row["fire"]:
            block = blocks[block_index]
            assert row["accept"] and row["bypass"] and not row["queued"], row
            assert len(received) == block["start"], row
            received.extend(row["items"])
            blocked_through = env.current_cycle + block["stall"]
            block_index += 1
        move = min(_WIDTH - (presented - consumed), len(received) - presented)
        assert row["moved"] == move, (move, row)
        presented += move
        visible = _output(env)
        assert visible == received[consumed:presented], (row, visible, received[consumed:presented])
        if consumed == len(program):
            break
    assert consumed == len(program) and release is None and not visible, trace[-3:]
    assert not env.monitor.get_errors(), env.monitor.get_errors()
    assert not env.get_errors(), env.get_errors()
    return dict(accepted=consumed, illegal_inputs=sum(ins is None for _, ins, _ in program),
                exceptions=sum(bool(item[-1]) for item in received))


@pytest.mark.funcov_tps("DLV-IB-FLOW-022", "DLV-IB-FLOW-028", "DLV-IB-FLOW-029")
@pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires real Frontend DUT")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
def test_ibuffer_exception_boundary(env, frontend_init_config):
    label = "bank-aligned-exception-boundary"
    base_seed, seed, rng = scenario_rng(label)
    base = rng.randrange(0x8010_0000, 0x8020_0000, 4096)
    cache = dict(hit_latency=rng.randint(1, 3), miss_latency=rng.randint(8, 16),
                 miss_rate=1.0, seed=seed)
    payload, program, blocks = _program(rng, base)
    params = dict(base=base, cache=cache, blocks=blocks, payload_sha256=hashlib.sha256(payload).hexdigest(),
                  illegal_pcs=[pc for pc, instr, _ in program if instr is None])
    record_scenario(env, label, base_seed=base_seed, seed=seed, parameters=params)
    initialize_frontend(env, make_program_init_config(
        env.config, reset_vector=base, images=(ProgramImage(payload, base),), icache_parameters=cache,
    ))
    report = dict(completed=False, seed=seed, parameters=params, trace=[])
    try:
        report.update(_exercise(env, program, blocks, report["trace"]))
        report["completed"] = True
    finally:
        env.backend_model.set_can_accept(1)
        Path(env.waveform_path).with_suffix(".ibuffer-flow.json").write_text(
            json.dumps(report, ensure_ascii=False) + "\n", encoding="utf-8",
        )
