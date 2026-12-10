"""Bare-mode program placement for directed VType tests."""

import random
from itertools import product

from env.support import random_pc, record_scenario, scenario_rng


def make_vtype_stream_program(rng: random.Random):
    kinds = ("vsetvli", "vsetivli", "vsetvli_reserved", "vsetivli_reserved")
    pairs = list(product(kinds, repeat=2))
    rng.shuffle(pairs)
    cases = [kind for pair in pairs for kind in pair]
    tail = ((["vsetvli", "vsetivli"] * 14) + (["vsetvli_reserved", "vsetivli_reserved"] * 2)) * rng.randint(32, 48)
    rng.shuffle(tail)
    cases.extend(tail)
    program = []
    gaps = []
    for kind in cases:
        zimm = rng.randrange(4) | (rng.randrange(4) << 3) | (rng.randrange(4) << 6)
        if kind.endswith("_reserved"):
            zimm |= 1 << 8
        rd, operand = rng.randrange(1, 32), rng.randrange(1, 32)
        program.append(
            (0xC0000000 if kind.startswith("vsetivli") else 0)
            | (zimm << 20) | (operand << 15) | (7 << 12) | (rd << 7) | 0x57
        )
        if not gaps:
            gaps = list(range(6))
            rng.shuffle(gaps)
        program.extend([0x13] * gaps.pop())
    return program + [0x13], cases


def make_vtype_followup_program(rng: random.Random) -> list[int]:
    program = []
    shapes = []
    for _ in range(rng.randint(32, 48)):
        if not shapes:
            shapes = [
                (immediate, setting)
                for immediate in (False, True) for setting in (0xD0, 0x49, 0x9A, 0x149)
            ]
            rng.shuffle(shapes)
        immediate, setting = shapes.pop()
        rd, operand = rng.randint(1, 31), rng.randint(1, 31)
        program.append(
            (0xC0000000 if immediate else 0) | (setting << 20) | (operand << 15) | (7 << 12) | (rd << 7) | 0x57
        )
    return program + [0x00000013]


def vtype_entry(env, scenario_id: str, *, ordinal: int = 0) -> int:
    scenario_key = f"zhaoxinran/vtype/entry/{scenario_id}"
    base_seed, seed, rng = scenario_rng(scenario_key, ordinal=ordinal)
    placement = random_pc(
        rng,
        va_range=(0x80000000, 0x80020000),
        pa_range=(0x80000000, 0x80020000),
        offsets=(0,),
        same_address=True,
        instruction_bytes=4,
    )
    record_scenario(
        env, scenario_key, base_seed=base_seed, seed=seed, ordinal=ordinal,
        parameters={"pc": placement.pc, "pa": placement.pa},
    )
    return placement.pc
