"""Exercise a partial cfVec across stalls, refills and recovery on Frontend RTL."""

import hashlib
import json
import os
from itertools import chain, cycle
from pathlib import Path

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.support import record_scenario, scenario_rng
from tests.py.icache.directed_dut.support import make_program_init_config
from tests.py.support.cfvec import iter_valid_cfvec_slots, read_cfvec_exception_bits
from tests.py.support.dut_support import read_dut_signal
from tests.py.support.instructions import encode_jal_x0

_WIDTH, _DEPTH = 8, 48


def _program(rng, base, partial_k_plan):
    """Pack 17..23 instructions per 64 B, varying the tail and bank alignment."""
    data, expected = bytearray(), []
    first_tail = None
    for line in range(20):
        tail = rng.randint(1, 7)
        widths = [2] * (2 * tail) + [4] * (16 - tail)
        rng.shuffle(widths)
        # When at least two slots remain, truncate the next fetch with a
        # cold JAL x0,+4. The architectural PC sequence stays sequential.
        jump = None
        if line == 0:
            first_tail = tail
            if tail < 7 and rng.choice((False, True)):
                # A repair at the block end can also open an input bubble.
                jump = len(widths) - 1
        elif line == 1 and first_tail < 7:
            jump = rng.randrange(7 - first_tail)
        if jump is not None:
            other = widths.index(4)
            widths[other], widths[jump] = widths[jump], widths[other]
        for index, width in enumerate(widths):
            rd = rng.randint(1, 31)
            imm = rng.randint(1, 31 if width == 2 else 2047)
            # Both ADDI and C.ADDI expand to ADDI rd,rd,imm.
            instr = (imm << 20) | (rd << 15) | (rd << 7) | 0x13
            if index == jump:
                instr = 0x0040006F
            raw = (rd << 7) | (imm << 2) | 1 if width == 2 else instr
            expected.append((base + len(data), instr, width == 2))
            data.extend(raw.to_bytes(width, "little"))
    # Two lines of eight-instruction blocks let the dense prefix drain.
    # Hold the last block while full RVI lines compete for the 48 entries.
    pressure_start = len(expected) + 3 * _WIDTH
    for i in range(8 * 16):
        instr = (rng.randint(1, 2047) << 20) | 0x13
        if i < 32 and i % _WIDTH == _WIDTH - 1:
            instr = encode_jal_x0(4)
        expected.append((base + len(data), instr, False))
        data.extend(instr.to_bytes(4, "little"))

    # Each target partial width gets four consecutive taken-JAL blocks.  A
    # phase arms only when both the registered output and next input block
    # have the selected width, so the one-transfer backend drive latency
    # still lands on the same width at the negative edge.
    assert tuple(sorted(partial_k_plan)) == (2, 3, 4, 6)
    positions = [0] + rng.sample([2, 4, 6], 3)
    loop_base = base + len(data)
    data.extend(b"\x01\x00" * 512)

    blocks = []
    for group, width in enumerate(partial_k_plan):
        for _ in range(4):
            block_index = len(blocks)
            pc = loop_base + 64 * block_index + positions[group]
            blocks.append((pc, width))

    loop = []
    loop_pcs = []
    for index, (pc, width) in enumerate(blocks):
        target_pc = blocks[(index + 1) % len(blocks)][0]
        jal_pc = pc + 2 * (width - 1)
        loop_pcs.append(jal_pc)
        jump = encode_jal_x0(target_pc - jal_pc)
        data[jal_pc - base:jal_pc - base + 4] = jump.to_bytes(4, "little")
        for offset in range(width - 1):
            loop.append((pc + 2 * offset, 0x00000013, True))
        loop.append((jal_pc, jump, False))
    loop_block_starts = [pc for pc, _ in blocks]
    loop_block_lengths = [width for _, width in blocks]
    return (bytes(data), expected, loop, pressure_start, loop_block_starts,
            loop_pcs,
            tuple(partial_k_plan), tuple(loop_block_lengths))


def _incoming(env, ib, expected, index):
    if not (ib("io_in_valid") and ib("io_in_ready")):
        return []
    mask = ib("io_in_bits_enqEnable")
    # At most 32 instructions after up to three leading alignment lanes.
    assert 0 < mask < (1 << 35) and not mask & ~ib("io_in_bits_valid")
    assert mask == ((1 << mask.bit_count()) - 1) << (index % 4), (index, mask)
    batch = []
    for i in range(mask.bit_length()):
        if not mask & (1 << i):
            continue
        pc = read_dut_signal(env, f"inner_ifu.s2_alignedInstrPcVec_{i}_addr", required=True) << 1
        item = (pc, ib(f"io_in_bits_instrs_{i}"), bool(ib(f"io_in_bits_isRvc_{i}")))
        want = next(expected)
        assert item == want, (env.current_cycle, i, item, want)
        batch.append(item + (
            ib(f"io_in_bits_ftqPtr_{i}_flag"), ib(f"io_in_bits_ftqPtr_{i}_value"),
            ib(f"io_in_bits_instrEndOffset_{i}_offset"),
        ))
    return batch


def _visible(env):
    port = env.backend_cfvec_if
    slots = list(iter_valid_cfvec_slots(port))
    assert slots == list(range(len(slots))), (env.current_cycle, slots)
    visible = []
    for i in slots:
        assert not read_cfvec_exception_bits(port, i), (env.current_cycle, i)
        assert not int(port.cfvec_cross_page_ipf_fix[i].value)
        visible.append((
            env.observed_cfvec_pc(i), int(port.cfvec_instr[i].value), bool(port.cfvec_is_rvc[i].value),
            int(port.cfvec_ftq_ptr_flag[i].value), int(port.cfvec_ftq_ptr_value[i].value),
            int(port.cfvec_ftq_offset[i].value),
        ))
    return visible


def _exercise(env, expected, stalls, starts, partial_k_plan, trace):
    def ib(name):
        return read_dut_signal(env, "inner_ibuffer." + name, required=True)

    # A post-rise XData write can be one evaluation ahead of numOut.
    # Pair native inputs at the falling edge with the following registered
    # output. Propagate callback failures back to pytest after Step.
    received = []
    sample = {}

    def before_rise(cycle):
        sample.clear()
        try:
            sample.update(
                cycle=int(cycle), accept=bool(ib("io_fromBackend_decodeCanAccept")),
                valid=bool(ib("io_in_valid")), ready=bool(ib("io_in_ready")),
                predicted=ib("io_in_bits_prevInstrCount"),
                resume=ib("io_fromBackend_resumingVType"), flush=ib("io_flush"),
                incoming=_incoming(env, ib, expected, len(received)),
                queued=ib("numValid"), num_out=ib("numOut"), bypass=bool(ib("useBypass")),
                deq=ib("deqPtrVec_0_value"), enq=ib("enqPtrDup_0_value"),
                deq_flag=ib("deqPtrVec_0_flag"), enq_flag=ib("enqPtrDup_0_flag"),
            )
        except Exception as exc:
            sample["error"] = exc

    env.dut.StepFal(before_rise)
    consumed = presented = 0
    visible = []
    release = None
    phase = blocked = partial_refills = 0
    drain_target = None
    predicted = None

    def drive_stall(cycle, active):
        nonlocal release
        # Queue the drive before the backend agent runs. On this binding
        # it reaches decode after one more transfer of the queue tail.
        if release is not None:
            if cycle == release:
                active.backend_model.set_can_accept(1)
            return
        # Contrast the tail with a full output after two wraps. A sustained
        # mixed stream can stay saturated indefinitely after the first stall.
        queued = ib("numValid")
        if ((phase == 0 and 0 < queued < _WIDTH)
                or (phase == 1 and consumed >= 2 * _DEPTH and queued >= _WIDTH)
                # Later stalls select a preplanned partial width after warm-up.
                # Requiring queued in {0, target} and a same-width next input
                # keeps the output width stable across the one-transfer
                # backend drive latency.
                or (2 <= phase < len(stalls)
                    and len(received) >= starts[phase - 2]
                    and len(visible) == partial_k_plan[phase - 2]
                    and queued in (0, partial_k_plan[phase - 2])
                    and ib("io_in_valid") and ib("io_in_ready")
                    and ib("io_in_bits_enqEnable").bit_count()
                    == partial_k_plan[phase - 2])):
            active.backend_model.set_can_accept(0)
            release = cycle + stalls[phase]

    env.register_pre_drive_cycle_observer(drive_stall)
    for _ in range(3600):
        env.step(1)
        if "error" in sample:
            raise sample["error"]
        assert sample.get("cycle") == env.current_cycle, sample
        incoming = sample["incoming"]
        row = dict(sample, visible=visible, incoming=len(incoming), consumed=consumed)
        trace.append(row)
        assert not row["resume"] and not row["flush"], row
        queued = len(received) - presented
        assert 0 <= queued <= _DEPTH and row["queued"] == queued, row
        assert (row["enq"], row["deq"]) == (len(received) % _DEPTH, presented % _DEPTH), row

        assert row["enq_flag"] == (len(received) // _DEPTH) % 2, row
        assert row["deq_flag"] == (presented // _DEPTH) % 2, row
        # IFU only defines the previous estimate for a live request.
        if row["valid"] and predicted is not None:
            assert row["ready"] == (predicted < _DEPTH - queued), (row, predicted)
        predicted = row["predicted"]
        n = len(visible)
        if row["accept"]:
            if blocked:
                assert blocked == stalls[phase] and n, row
                phase += 1
                blocked = 0
                release = None
                if phase == len(stalls):
                    drain_target = len(received) + 2 * _DEPTH
            consumed += n
            # This stream has no VSet. Only an empty queue can bypass.
            move = min(_WIDTH, queued or len(incoming))
            if incoming:
                assert row["bypass"] == (queued == 0), row
        else:
            assert release is not None and not row["bypass"], row
            if not blocked:
                if phase == 0:
                    assert 0 < n < _WIDTH, ("expected a partial output", row)
                elif phase == 1:
                    assert n == _WIDTH and consumed >= 2 * _DEPTH, ("expected full after wrap", row)
            blocked += 1
            move = min(_WIDTH - n, queued)
            if 0 < n < _WIDTH:
                row["supply"] = "empty" if not queued else "short" if queued < _WIDTH - n else "enough"
                partial_refills += int(move > 0)
        assert row["num_out"] == move, (row, move)
        received.extend(incoming)
        presented += move
        visible = _visible(env)
        assert visible == received[consumed:presented], (row, visible, received[consumed:presented])
        if drain_target is not None and consumed >= drain_target:
            break
    assert phase == len(stalls) and drain_target is not None and consumed >= drain_target, trace[-3:]
    assert partial_refills, "no queued instructions arrived behind a held partial cfVec"
    assert not env.monitor.get_errors(), env.monitor.get_errors()
    assert not env.get_errors(), env.get_errors()
    return dict(accepted=consumed, enqueued=len(received), partial_refills=partial_refills,
                enq_wraps=len(received) // _DEPTH, deq_wraps=presented // _DEPTH)


@pytest.mark.funcov_tps("DLV-IB-FLOW-003", "DLV-IB-FLOW-006", "DLV-IB-FLOW-008",
                        "DLV-IB-FLOW-009", "DLV-IB-FLOW-012", "DLV-IB-FLOW-015",
                        "DLV-IB-FLOW-016", "DLV-IB-FLOW-027")
@pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires real Frontend DUT")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
def test_ibuffer_partial_backpressure(env, frontend_init_config):
    label = "mixed-stream-partial-stalls"
    base_seed, seed, rng = scenario_rng(label)
    _, partial_k_seed, partial_k_rng = scenario_rng(f"{label}/partial-k")
    partial_k_plan = tuple(partial_k_rng.sample((2, 3, 4, 6), 4))
    base = rng.randrange(0x8010_0000, 0x8020_0000, 4096)
    stalls = [rng.randint(32, 52), rng.randint(16, 31)]
    cache = dict(hit_latency=rng.randint(1, 3), miss_latency=rng.randint(8, 16),
                 miss_rate=1.0, seed=seed)
    (payload, prefix, loop, pressure_start, loop_block_starts, loop_pcs,
     phase_ks, block_lengths) = _program(rng, base, partial_k_plan)
    # Warm up for 12..16 laps, then alternate short and sustained holds.
    warm = len(prefix) + rng.randint(12, 16) * len(loop)
    starts = [pressure_start, warm, warm + rng.randint(27, 33), warm + rng.randint(67, 73)]
    stalls.extend([rng.randint(32, 45), rng.randint(8, 13), rng.randint(1, 4), rng.randint(10, 18)])
    params = dict(base=base, stalls=stalls, cache=cache, payload_sha256=hashlib.sha256(payload).hexdigest(),
                  jump_pcs=[pc for pc, instr, _ in prefix if instr == 0x0040006F],
                  loop_pcs=loop_pcs, loop_block_starts=loop_block_starts,
                  prefix_count=len(prefix), starts=starts,
                  partial_k_seed=partial_k_seed, partial_k_plan=list(phase_ks),
                  loop_block_lengths=list(block_lengths), loop_lap_instructions=len(loop))
    record_scenario(env, label, base_seed=base_seed, seed=seed, parameters=params)
    initialize_frontend(env, make_program_init_config(
        env.config, reset_vector=base, images=(ProgramImage(payload, base),), icache_parameters=cache,
    ))
    report = dict(completed=False, seed=seed, parameters=params, trace=[])
    try:
        report.update(_exercise(env, chain(prefix, cycle(loop)), stalls, starts,
                                phase_ks, report["trace"]))
        report["completed"] = True
    finally:
        env.backend_model.set_can_accept(1)
        Path(env.waveform_path).with_suffix(".ibuffer-flow.json").write_text(
            json.dumps(report, ensure_ascii=False) + "\n", encoding="utf-8",
        )
