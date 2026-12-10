import hashlib
import json
import os
import logging
from pathlib import Path
from random import Random
from typing import Iterable

import pytest

from env.sequences import CheckPcSequence, LoadProgramSequence, RunUntilCommitSequence
from env.core.transactions import CommitTarget, PcSequenceExpectation, ProgramImage
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.support import record_scenario, scenario_rng
from tests.py.support.translation_faults import _capture_cfvec_deliveries
from tests.py.bpu.support import (
    check_branch_loop, initialize_branch_entry, jal_forward_program, make_branch_position_plan,
)


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
logger = logging.getLogger(__name__)

NOP = 0x00000013
pytestmark = pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True,
)


def _jal(rd: int, offset: int) -> int:
    """Encode JAL rd, offset (PC-relative, must be even)."""
    imm = offset & 0x1FFFFF
    return (
        (((imm >> 20) & 0x1) << 31)
        | (((imm >> 1) & 0x3FF) << 21)
        | (((imm >> 11) & 0x1) << 20)
        | (((imm >> 12) & 0xFF) << 12)
        | (rd << 7)
        | 0x6F
    )


def _beq(rs1: int, rs2: int, offset: int) -> int:
    """Encode BEQ rs1, rs2, offset (PC-relative, must be even)."""
    imm = offset & 0x1FFF
    return (
        (((imm >> 12) & 0x1) << 31)
        | (((imm >> 5) & 0x3F) << 25)
        | (rs2 << 20)
        | (rs1 << 15)
        | (((imm >> 1) & 0xF) << 8)
        | (((imm >> 11) & 0x1) << 7)
        | 0x63
    )


def _bne(rs1: int, rs2: int, offset: int) -> int:
    """Encode BNE rs1, rs2, offset (PC-relative, must be even)."""
    imm = offset & 0x1FFF
    return (
        (((imm >> 12) & 0x1) << 31)
        | (((imm >> 5) & 0x3F) << 25)
        | (rs2 << 20)
        | (rs1 << 15)
        | (0x1 << 12)                    # funct3 = 1 (BNE)
        | (((imm >> 1) & 0xF) << 8)
        | (((imm >> 11) & 0x1) << 7)
        | 0x63
    )


def _instructions_to_bytes(instructions: Iterable[int]) -> bytes:
    buf = bytearray()
    for instr in instructions:
        buf.extend((int(instr) & 0xFFFFFFFF).to_bytes(4, "little"))
    return bytes(buf)


def _rand_resolve_delays(rng: Random, env) -> tuple:
    """Randomize backend resolve delays and return (min_d, max_d)."""
    min_d = rng.randint(1, 6)
    max_d = rng.randint(min_d + 1, min_d + 12)
    env.backend_model.resolve_min_delay = min_d
    env.backend_model.resolve_max_delay = max_d
    return min_d, max_d


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_jal_forward_jump_observes_target_pc(env):
    scenario_key = "zhaoxinran/multi-branch/jal-forward-target"
    base_seed, seed, rng = scenario_rng(scenario_key)
    placement, payload, target_pc = jal_forward_program(rng)
    pc = placement.pc
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "source_pc": pc,
            "target_pc": target_pc,
            "payload_sha256": hashlib.sha256(payload).hexdigest(),
            "expected_path": "forward_jal_target_observed",
        },
    )

    LoadProgramSequence(image=ProgramImage(payload=payload, base_addr=placement.pa)).run(env)
    initialize_frontend(env, FrontendInitConfig(reset_vector=pc, bare_mode=True, reset_cycles=20))
    env.monitor.set_expected_pc(pc)

    assert CheckPcSequence(
        expectation=PcSequenceExpectation(
            expected_pcs=(pc, target_pc),
            max_cycles=600,
        ),
    ).run(env)
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_jal_resolve_drains_pending_queue(env):
    scenario_key = "zhaoxinran/multi-branch/jal-resolve-drain"
    base = initialize_branch_entry(env, scenario_key)
    base_seed, seed, rng = scenario_rng(scenario_key)
    min_delay, max_delay = _rand_resolve_delays(rng, env)

    prog = [NOP] * 64
    prog[8] = _jal(0, 8)
    payload = _instructions_to_bytes(prog)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": base,
            "jal_pc": base + 8 * 4,
            "target_pc": base + 10 * 4,
            "resolve_min_delay": min_delay,
            "resolve_max_delay": max_delay,
            "payload_sha256": hashlib.sha256(payload).hexdigest(),
            "expected_path": "jal_resolve_queue_drains",
        },
    )

    LoadProgramSequence(image=ProgramImage(payload=payload, base_addr=base), step_cycles=1).run(env)
    commits = RunUntilCommitSequence(target=CommitTarget(target_count=6, max_cycles=3000)).run(env)

    assert commits >= 6
    assert len(env.backend_model._pending_resolves) == 0
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_multi_branch_random_positions(env):
    """Multiple JAL/BEQ at stride-spaced random positions; backward JAL loop at end.

    Program layout:
        [0, stride, 2*stride, ...]  — JAL+4 or BEQ+4, each targets the next instruction
        [prog_size - 1]             — JAL back to BASE (infinite loop)
        everywhere else             — NOP

    Randomized: prog_size, stride, branch type at each slot, resolve delays.
    """
    scenario_key = "zhaoxinran/multi-branch/random-positions"
    base = initialize_branch_entry(env, scenario_key)
    base_seed, seed, rng = scenario_rng(scenario_key)
    prog_size = rng.choice([64, 96, 128])
    stride = rng.randint(2, 5)
    min_d, max_d = _rand_resolve_delays(rng, env)

    prog = [NOP] * prog_size
    prog[prog_size - 1] = _jal(0, -(prog_size - 1) * 4)   # loop back to BASE

    n_jal = 0
    n_beq = 0
    positions = []
    plan = make_branch_position_plan(rng, prog_size, stride)
    for pos, kind in plan:
        if kind == "jal":
            prog[pos] = _jal(0, 4)
            n_jal += 1
        else:
            prog[pos] = _beq(0, 0, 4)
            n_beq += 1
        positions.append(pos)
    assert n_jal > 0 and n_beq > 0

    target_instructions = rng.randint(2048, 4096)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": base,
            "prog_size": prog_size,
            "stride": stride,
            "positions": positions,
            "cfi_plan": plan,
            "n_jal": n_jal,
            "n_beq": n_beq,
            "resolve_delay": [min_d, max_d],
            "target_instructions": target_instructions,
            "program_sha256": hashlib.sha256(_instructions_to_bytes(prog)).hexdigest(),
        },
    )

    logger.info(
        "seed=%d prog_size=%d stride=%d positions=%s n_jal=%d n_beq=%d "
        "resolve_delay=[%d,%d] target_instructions=%d",
        seed, prog_size, stride, positions, n_jal, n_beq, min_d, max_d, target_instructions,
    )

    checked = check_branch_loop(env, prog, base, instruction_count=target_instructions)
    stats = env.branch_checker.get_stats()

    logger.info("checked_instructions=%d stats=%s", checked, stats)

    assert checked >= target_instructions
    # The backward-loop JAL is always on the critical path, so jump count must be >= 1.
    assert stats["by_type"]["jump"] >= 1
    if n_beq > 0:
        assert stats["by_type"]["branch"] >= 1


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_multi_cfi_per_ftq_entry(env):
    """Multiple CFI instructions per FTQ entry, distinct start_addr per entry.

    Program layout (BLOCK_SIZE=16 instructions = 64-byte fetch block):
        block 0 .. block N-2 : beqs_per_block BEQ instructions spaced INNER_STRIDE
                               apart.  The first beqs_per_block-1 BEQs jump within
                               the same block (short forward skip) so all of them
                               are on the execution path.  The last BEQ in each
                               block jumps to the start of the NEXT block, making
                               the target cross a fetch-block boundary.

        block N-1            : all NOPs + backward JAL to a random non-first block.

    This ensures:
      - Multiple CFIs per FTQ entry (>= 2 BEQs dispatched from the same block).
      - At least one CFI target per block crosses a fetch-block boundary.
      - Each FTQ entry has a distinct start_addr (base + 0x40, base + 0x80, ...).
    """
    scenario_key = "zhaoxinran/multi-branch/multi-cfi-per-ftq-entry"
    base = initialize_branch_entry(env, scenario_key)
    base_seed, seed, rng = scenario_rng(scenario_key)

    BLOCK_SIZE = 16       # 16 × 4 B = 64-byte fetch block
    INNER_STRIDE = 2      # instruction distance between consecutive within-block BEQs

    block_count    = rng.randint(3, 6)
    beqs_per_block = rng.randint(2, 4)
    min_d, max_d   = _rand_resolve_delays(rng, env)

    prog_size = block_count * BLOCK_SIZE
    prog = [NOP] * prog_size

    n_beq = 0
    for blk in range(block_count - 1):
        next_block_start = (blk + 1) * BLOCK_SIZE
        for k in range(beqs_per_block):
            pos = blk * BLOCK_SIZE + k * INNER_STRIDE
            if k < beqs_per_block - 1:
                # Within-block target: keeps execution in the same block so all
                # subsequent BEQs are reached.
                offset_bytes = INNER_STRIDE * 4
            else:
                # Cross-block target: jumps to the start of the next block.
                offset_bytes = (next_block_start - pos) * 4
            prog[pos] = _beq(0, 0, offset_bytes)
            n_beq += 1

    # Backward JAL to a noninitial block boundary.
    loop_target_block = rng.randint(1, block_count - 2)
    loop_target_pos   = loop_target_block * BLOCK_SIZE
    jal_pos           = prog_size - 1
    prog[jal_pos] = _jal(0, (loop_target_pos - jal_pos) * 4)

    target_instructions = rng.randint(2048, 4096)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": base,
            "block_count": block_count,
            "beqs_per_block": beqs_per_block,
            "loop_target_block": loop_target_block,
            "resolve_delay": [min_d, max_d],
            "target_instructions": target_instructions,
            "program_sha256": hashlib.sha256(_instructions_to_bytes(prog)).hexdigest(),
        },
    )

    logger.info(
        "seed=%d block_count=%d beqs_per_block=%d n_beq=%d loop_target_block=%d "
        "resolve_delay=[%d,%d] target_instructions=%d",
        seed, block_count, beqs_per_block, n_beq, loop_target_block,
        min_d, max_d, target_instructions,
    )

    accepted = _capture_cfvec_deliveries(env, accepted_only=True)
    checked = check_branch_loop(env, prog, base, instruction_count=target_instructions)
    stats = env.branch_checker.get_stats()
    groups = []
    for item in accepted:
        pointer = [item["ftq_flag"], item["ftq_value"]]
        if not groups or groups[-1]["pointer"] != pointer:
            groups.append({"pointer": pointer, "first_cycle": item["cycle"], "cfi_pcs": []})
        if item["instr"] & 0x7F in (0x63, 0x6F, 0x67) and not item["exception_bits"]:
            groups[-1]["cfi_pcs"].append(item["pc"])
    multiple_cfi = [group for group in groups if len(set(group["cfi_pcs"])) >= 2]
    Path(env.waveform_path).with_suffix(".branch-cfi.json").write_text(json.dumps({
        "checked_instructions": checked, "ftq_groups": groups,
        "multiple_cfi_groups": multiple_cfi,
    }, indent=2) + "\n", encoding="utf-8")
    assert multiple_cfi, {"reason": "no FTQ delivery contained multiple distinct CFIs", "groups": groups}

    logger.info("checked_instructions=%d stats=%s", checked, stats)

    assert checked >= target_instructions
    assert stats["by_type"]["jump"] >= 1
    # At least one full loop iteration worth of branches
    assert stats["by_type"]["branch"] >= (block_count - 1) * beqs_per_block


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_multi_branch_dense_loop(env):
    """Dense branch loop: BEQ every beq_stride instructions, then backward JAL.

    Program layout (example beq_stride=2, loop_size=8):
        [0]  BEQ +8   → skip to [2]
        [1]  NOP      (skipped)
        [2]  BEQ +8   → skip to [4]
        [3]  NOP      (skipped)
        [4]  BEQ +8   → skip to [6]
        [5]  NOP      (skipped)
        [6]  NOP
        [7]  JAL back to [0]

    Randomized: loop_size, beq_stride, target_instructions, resolve delays.
    """
    scenario_key = "zhaoxinran/multi-branch/dense-loop"
    base = initialize_branch_entry(env, scenario_key)
    base_seed, seed, rng = scenario_rng(scenario_key)

    loop_size = rng.randint(8, 16)
    beq_stride = rng.randint(2, 3)
    target_instructions = rng.randint(2048, 4096)
    min_d, max_d = _rand_resolve_delays(rng, env)

    prog = [NOP] * loop_size
    prog[loop_size - 1] = _jal(0, -(loop_size - 1) * 4)   # loop back to BASE

    n_beq = 0
    beq_positions = []
    pos = 0
    while pos + beq_stride < loop_size - 1:
        prog[pos] = _beq(0, 0, beq_stride * 4)    # always-taken branch over beq_stride NOPs
        n_beq += 1
        beq_positions.append(pos)
        pos += beq_stride

    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": base,
            "loop_size": loop_size,
            "beq_stride": beq_stride,
            "beq_positions": beq_positions,
            "resolve_delay": [min_d, max_d],
            "target_instructions": target_instructions,
            "program_sha256": hashlib.sha256(_instructions_to_bytes(prog)).hexdigest(),
        },
    )

    logger.info(
        "seed=%d loop_size=%d beq_stride=%d beq_positions=%s n_beq=%d "
        "resolve_delay=[%d,%d] target_instructions=%d",
        seed, loop_size, beq_stride, beq_positions, n_beq, min_d, max_d, target_instructions,
    )

    checked = check_branch_loop(env, prog, base, instruction_count=target_instructions)
    stats = env.branch_checker.get_stats()

    logger.info("checked_instructions=%d stats=%s", checked, stats)

    assert checked >= target_instructions
    assert stats["by_type"]["jump"] >= 1
    if n_beq > 0:
        assert stats["by_type"]["branch"] >= 1


def _make_multi_segment_program(rng: Random, program_size: int, segment_count: int):
    segment_length = program_size // segment_count
    program = [NOP] * program_size
    parameters = []
    branch_counts = {"beq": 0, "bne": 0}
    for index in range(segment_count):
        start = index * segment_length
        tail = start + segment_length - 1
        skip = rng.randint(1, 3)
        beq_density, bne_density = rng.uniform(0.05, 0.15), rng.uniform(0.05, 0.15)
        entry_branches = ["beq", "bne"]
        rng.shuffle(entry_branches)
        parameters.append({
            "skip": skip, "beq_density": beq_density, "bne_density": bne_density,
            "entry_branches": entry_branches,
        })
        for offset, kind in enumerate(entry_branches):
            program[start + offset] = (_beq if kind == "beq" else _bne)(0, 0, 4)
            branch_counts[kind] += 1
        for position in range(start + len(entry_branches), tail):
            effective_skip = min(skip, tail - 1 - position)
            if effective_skip < 1:
                continue
            if rng.random() < beq_density:
                program[position] = _beq(0, 0, effective_skip * 4)
                branch_counts["beq"] += 1
            elif rng.random() < bne_density:
                program[position] = _bne(0, 0, effective_skip * 4)
                branch_counts["bne"] += 1
        target = (index + 1) * segment_length if index + 1 < segment_count else 0
        program[tail] = _jal(0, (target - tail) * 4)
    return program, parameters, branch_counts["beq"], branch_counts["bne"]


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_multi_segment_branch_loop(env):
    """Large program (>=1000 instrs) split into N_SEG segments chained by JALs.

    Each segment has per-segment BEQ (always-taken) and BNE (always-not-taken)
    branches at randomized density, plus an end-of-segment JAL.  Segments 0..N-2
    end with a forward JAL to the next segment start; segment N-1 ends with a
    backward JAL to BASE, forming one large outer loop.

    Assertions:
      - checked instructions >= target_instructions (no deadlock)
      - no monitor errors
      - jump count >= N_SEG (each segment's JAL committed at least once)
      - branch count >= 1 if any BEQ/BNE was placed
    """
    scenario_key = "zhaoxinran/multi-branch/large-loop-multi-segment"
    base = initialize_branch_entry(env, scenario_key)
    base_seed, seed, rng = scenario_rng(scenario_key)

    prog_size = rng.choice([1024, 1280, 1536])
    N_SEG     = rng.randint(3, 6)
    seg_len   = prog_size // N_SEG
    min_d, max_d = _rand_resolve_delays(rng, env)

    prog, segment_parameters, n_beq_placed, n_bne_placed = _make_multi_segment_program(rng, prog_size, N_SEG)

    target_instructions = rng.randint(2048, 4096)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": base,
            "prog_size": prog_size,
            "segment_count": N_SEG,
            "segment_length": seg_len,
            "segments": segment_parameters,
            "n_beq": n_beq_placed,
            "n_bne": n_bne_placed,
            "resolve_delay": [min_d, max_d],
            "target_instructions": target_instructions,
            "program_sha256": hashlib.sha256(_instructions_to_bytes(prog)).hexdigest(),
        },
    )

    logger.info(
        "seed=%d prog_size=%d N_SEG=%d seg_len=%d n_beq=%d n_bne=%d "
        "resolve_delay=[%d,%d] target_instructions=%d",
        seed, prog_size, N_SEG, seg_len, n_beq_placed, n_bne_placed,
        min_d, max_d, target_instructions,
    )

    checked = check_branch_loop(env, prog, base, instruction_count=target_instructions)
    stats = env.branch_checker.get_stats()

    logger.info("checked_instructions=%d stats=%s", checked, stats)

    assert checked >= target_instructions
    assert not env.monitor.get_errors()
    assert stats["by_type"]["jump"] >= N_SEG
    if n_beq_placed > 0 or n_bne_placed > 0:
        assert stats["by_type"]["branch"] >= 1
