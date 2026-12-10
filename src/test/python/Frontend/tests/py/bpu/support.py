"""Program placement for directed branch tests."""

import json
import random
from dataclasses import replace
from pathlib import Path

from env.core.transactions import ProgramImage
from env.model.golden_trace import GoldenTrace
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.sequences import LoadProgramSequence, RunUntilGoldenTraceCompleteSequence
from env.support import PcBoundary, PcMapping, RandomPc, random_pc, scenario_rng
from tests.py.support.instructions import encode_jal_x0


def make_branch_position_plan(rng: random.Random, program_size: int, stride: int) -> list[tuple[int, str]]:
    positions = list(range(0, program_size // 2, stride))
    kinds = ["jal", "beq"]
    rng.shuffle(kinds)
    order = [kinds[0], kinds[0], kinds[1], kinds[1], kinds[0]]
    order.extend(rng.choice(kinds) for _ in range(len(positions) - len(order)))
    return list(zip(positions, order, strict=True))


def check_branch_loop(env, instructions: list[int], base: int, *, instruction_count: int) -> int:
    payload = b"".join(instruction.to_bytes(4, "little") for instruction in instructions)
    LoadProgramSequence(image=ProgramImage(payload=payload, base_addr=base), step_cycles=0).run(env)
    decoded = {entry.pc: entry for entry in GoldenTrace.from_memory(env.memory, base, len(instructions)).entries}
    entries = []
    pc = base
    for index in range(instruction_count + 64):
        entry = decoded[pc]
        taken = entry.taken
        if entry.kind == "branch":
            assert (entry.instr >> 15) & 0x3FF == 0  # Both source registers are x0.
            assert (entry.instr >> 12) & 7 in (0, 1)
            taken = (entry.instr >> 12) & 7 == 0
        entries.append(replace(entry, index=index, taken=taken))
        pc = entry.target_pc if taken else pc + entry.size
    trace = GoldenTrace(entries)
    delays = env.backend_model.resolve_min_delay, env.backend_model.resolve_max_delay
    env.backend_model.set_golden_trace(trace)
    env.backend_model.resolve_min_delay, env.backend_model.resolve_max_delay = delays
    checked = 0

    def compare_matched(cycle, active_env):
        nonlocal checked
        for slot in active_env.monitor.cycle_snapshot.cfvec.slots:
            if not slot.valid or checked >= trace.cursor:
                continue
            reference = trace.entries[checked]
            if active_env.observed_cfvec_pc(slot.slot) != reference.pc:
                continue
            assert slot.instr == reference.instr and not slot.is_rvc and not slot.exception_bits, {
                "cycle": cycle, "index": checked, "expected": reference, "actual": slot,
            }
            checked += 1
        assert checked == trace.cursor, {"cycle": cycle, "checked": checked, "cursor": trace.cursor}

    env.register_cycle_observer(compare_matched)
    result = RunUntilGoldenTraceCompleteSequence(max_cycles=120000, target_cursor=instruction_count).run(env)
    errors = env.get_errors()
    Path(env.waveform_path).with_suffix(".branch-stream.json").write_text(json.dumps({
        "completed": result.ok and checked >= instruction_count and not errors,
        "target_instructions": instruction_count, "checked_instructions": checked,
        "ftq_commits": env.backend_model.get_stats()["commit_count"],
        "random_scenarios": env.random_scenario_records, "errors": errors,
    }, indent=2) + "\n", encoding="utf-8")
    assert result.ok and checked >= instruction_count >= 2048, result
    assert not errors, errors
    return checked


def initialize_branch_entry(env, scenario_key: str) -> int:
    region = (0x8000_0000, 0x8010_0000)
    entry = random_pc(
        scenario_rng(f"{scenario_key}/pc")[2],
        va_range=region, pa_range=region, offsets=(0,), same_address=True,
    )
    initialize_frontend(env, FrontendInitConfig(reset_vector=entry.pc))
    return entry.pc


def jal_forward_program(rng: random.Random) -> tuple[RandomPc, bytes, int]:
    page_size = 0x1000
    image_size = 64 * 4
    region_size = 32 * page_size
    entries = tuple(
        offset for offset in range(0, region_size, 64)
        if offset % page_size + image_size <= page_size
    )
    placement = random_pc(
        rng,
        mappings=(PcMapping(0x80000000, 0x80000000, region_size),),
        entry_offsets=entries,
        boundaries=(PcBoundary(64, relation="start"),),
        same_address=True,
        instruction_bytes=4,
    )
    target_pc = placement.pc + 4 * rng.randint(2, 16)
    program = [0x00000013] * 64
    program[0] = encode_jal_x0(target_pc - placement.pc)
    payload = b"".join(instr.to_bytes(4, "little") for instr in program)
    return placement, payload, target_pc
