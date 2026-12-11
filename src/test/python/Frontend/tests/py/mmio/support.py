"""MMIO redirect scenarios shared by directed tests."""

import hashlib
import random

from env.core.transactions import BackendRedirectClass, ProgramImage
from env.funcov.py.ifu import mmio_nc_owner_funcov as owner_funcov
from env.model.golden_trace import TraceEntry
from env.sequences import LoadProgramSequence
from env.support import PcBoundary, PcMapping, RandomPc, random_pc
from tests.py.support.dut_support import _wait_for_req_delta, _wait_for_resp_delta, run_until
from tests.py.support.instructions import encode_jal_x0
from tests.py.support import uncache_scenarios as uncache


def load_mmio_payload(env, payload: bytes, *, base: int = uncache._MMIO_BASE) -> None:
    env.memory.mmio_ranges.append((base, base + len(payload)))
    LoadProgramSequence(
        image=ProgramImage(payload=bytes(payload), base_addr=base),
        step_cycles=0,
    ).run(env)


def load_random_mmio_stream(env, rng: random.Random, payload: bytes) -> int:
    page_size = uncache._SV39_PAGE_SIZE
    block_size = uncache._FETCH_BLOCK_SIZE
    mapped_size = ((len(payload) + page_size - 1) // page_size) * page_size
    placement = random_pc(
        rng,
        mappings=(PcMapping(uncache._MMIO_BASE, uncache._MMIO_BASE, mapped_size),),
        entry_offsets=tuple(range(0, mapped_size - len(payload) + 1, block_size)),
        same_address=True,
        memory="mmio",
    )
    load_mmio_payload(env, payload, base=placement.pa)
    return placement.pc


def make_single_beat_program(rng: random.Random, instruction_count: int):
    payload = bytearray()
    expected = []
    for index in range(instruction_count):
        is_rvc = len(payload) % uncache._UNCACHE_BEAT_BYTES == 6 or (
            index != 1 and (index == 0 or bool(rng.getrandbits(1)))
        )
        instruction = uncache._CNOP if is_rvc else (rng.randrange(1 << 12) << 20) | 0x13
        expected.append((len(payload), uncache._ADDI_X0_X0_0 if is_rvc else instruction, is_rvc))
        payload.extend(instruction.to_bytes(2 if is_rvc else 4, "little"))
    payload.extend(uncache._CNOP.to_bytes(2, "little") * 128)
    return bytes(payload), expected


def prepare_mmio_cnop_stream(env, rng: random.Random) -> int:
    return load_random_mmio_stream(env, rng, uncache._CNOP.to_bytes(2, "little") * 256)


def prepare_normal_and_mmio_cnop_stream(env, rng: random.Random) -> tuple[int, int]:
    payload = uncache._CNOP.to_bytes(2, "little") * 256
    mmio_pc = load_random_mmio_stream(env, rng, payload)
    normal_pc = random_pc(
        rng,
        va_range=(uncache._NORMAL_BASE, uncache._NORMAL_BASE + 0x10_0000),
        pa_range=(uncache._NORMAL_BASE, uncache._NORMAL_BASE + 0x10_0000),
        offsets=(0,), same_address=True,
    ).pc
    LoadProgramSequence(image=ProgramImage(payload=payload, base_addr=normal_pc), step_cycles=0).run(env)
    return normal_pc, mmio_pc


def mmio_page_tail_entry(rng: random.Random, *, is_rvc: bool, bare: bool = True) -> RandomPc:
    page_size = uncache._SV39_PAGE_SIZE
    return random_pc(
        rng,
        mappings=(PcMapping(uncache._MMIO_BASE if bare else uncache._NORMAL_BASE,
                            uncache._MMIO_BASE, 0x10_0000),),
        entry_offsets=tuple(offset + page_size - 2 for offset in range(0, 0x10_0000, 8 * page_size)),
        boundaries=(PcBoundary(page_size, width=2 if is_rvc else 4,
                               relation="within" if is_rvc else "cross"),),
        instruction_bytes=2 if is_rvc else 4,
        same_address=bare,
        memory="mmio",
    )


def prepare_mmio_page_tail_stream(env, rng: random.Random, *, is_rvc: bool = False) -> int:
    pc = mmio_page_tail_entry(rng, is_rvc=is_rvc).pc
    load_mmio_payload(env, uncache._page_tail_payload(is_rvc=is_rvc), base=uncache._page_align_down(pc))
    return pc


def prepare_sv39_mmio_page_tail(env, rng: random.Random) -> tuple[int, int, bytes]:
    placement = mmio_page_tail_entry(rng, is_rvc=False, bare=False)
    payload = uncache._ADDI_X0_X0_0.to_bytes(4, "little") + uncache._CNOP.to_bytes(2, "little") * 8
    first_page = uncache._page_align_down(placement.pa)
    env.memory.mmio_ranges.append((first_page, first_page + 2 * uncache._SV39_PAGE_SIZE))
    LoadProgramSequence(image=ProgramImage(payload=payload, base_addr=placement.pa), step_cycles=0).run(env)
    return placement.va, placement.pa, payload


def mmio_non_crossing_rvi_stream(
    rng: random.Random,
) -> tuple[list[ProgramImage], list[TraceEntry]]:
    """Link randomized single-beat RVI runs on distinct MMIO pages."""
    beat_bytes = uncache._UNCACHE_BEAT_BYTES
    page_size = uncache._SV39_PAGE_SIZE
    beats_per_page = page_size // beat_bytes
    page_count = rng.randint(8, 12)
    targets_per_page = [rng.randint(256, 384) for _ in range(page_count)]
    # A 1 MiB window keeps any pair of entries within the signed JAL displacement.
    pages = rng.sample(range(0x10_0000 // page_size), page_count)
    placements = []
    for page, targets in zip(pages, targets_per_page):
        first_beat = rng.randrange(beats_per_page - (targets + 2) + 1)
        base = uncache._MMIO_BASE + page * page_size + first_beat * beat_bytes
        offsets = []
        pcs = []
        for beat in range(targets):
            if not offsets:
                offsets = [0, 2, 4]
                rng.shuffle(offsets)
            pcs.append(base + beat * beat_bytes + offsets.pop())
        placements.append((base, pcs))

    images = []
    trace = []
    for index, (base, pcs) in enumerate(placements):
        image_beats = len(pcs) + 2
        payload = bytearray(uncache._CNOP.to_bytes(2, "little") * (image_beats * beat_bytes // 2))
        cursor = pcs[0]
        for pc in pcs:
            for padding_pc in range(cursor, pc, 2):
                trace.append(TraceEntry(len(trace), padding_pc, uncache._CNOP, 2))
            offset = pc - base
            instruction = (rng.randrange(1 << 12) << 20) | 0x13
            payload[offset:offset + 4] = instruction.to_bytes(4, "little")
            trace.append(TraceEntry(len(trace), pc, instruction, 4))
            cursor = pc + 4

        if index + 1 < page_count:
            target_pc = placements[index + 1][1][0]
            jump_pc = rng.choice([
                pc for pc in range(cursor, base + (image_beats - 1) * beat_bytes, 2)
                if pc % beat_bytes <= beat_bytes - 4
            ])
            for padding_pc in range(cursor, jump_pc, 2):
                trace.append(TraceEntry(len(trace), padding_pc, uncache._CNOP, 2))
            jump = encode_jal_x0(target_pc - jump_pc)
            offset = jump_pc - base
            payload[offset:offset + 4] = jump.to_bytes(4, "little")
            trace.append(TraceEntry(len(trace), jump_pc, jump, 4, kind="jump", taken=True, target_pc=target_pc))
        else:
            # Keep the monitor active on the cycle when the final RVI consumes its trace entry.
            trace.append(TraceEntry(len(trace), cursor, uncache._CNOP, 2))
        images.append(ProgramImage(payload=bytes(payload), base_addr=base))
    return images, trace


def prepare_mmio_cross_beat_stream(env, rng: random.Random) -> tuple[int, int]:
    cnop = uncache._CNOP.to_bytes(2, "little")
    payload = cnop * 3 + uncache._ADDI_X0_X0_0.to_bytes(4, "little") + cnop * 128
    first_beat = load_random_mmio_stream(env, rng, payload)
    return first_beat + uncache._UNCACHE_BEAT_BYTES - 2, first_beat


def prepare_non_crossing_rvi_offsets(env, rng: random.Random) -> tuple[int, int, int]:
    beats = rng.sample(range(0, 0x800, uncache._UNCACHE_BEAT_BYTES), 3)
    offsets = [beat + within_beat for beat, within_beat in zip(beats, (0, 2, 4))]
    rng.shuffle(offsets)
    payload = bytearray(uncache._CNOP.to_bytes(2, "little") * ((max(offsets) + 4 + 256) // 2))
    for offset in offsets:
        payload[offset:offset + 4] = uncache._ADDI_X0_X0_0.to_bytes(4, "little")
    base = load_random_mmio_stream(env, rng, bytes(payload))
    return base + offsets[0], base + offsets[1], base + offsets[2]


def configure_random_mmio_latency(
    env, rng: random.Random, *, minimum: int = 1, maximum: int = 16,
) -> int:
    latency = rng.randint(minimum, maximum)
    env.uncache_agent.configure(latency=latency)
    return latency


def capture_mmio_snapshots(env, *, enabled=lambda: True) -> list[dict[str, int | None]]:
    snapshots: list[dict[str, int | None]] = []

    def capture(cycle: int, active_env) -> None:
        if not enabled():
            return
        sample = owner_funcov._snapshot(active_env.functional_coverage, active_env.dut)
        sample["cycle"] = int(cycle)
        snapshots.append(sample)

    env.register_cycle_observer(capture)
    return snapshots


def capture_accepted_mmio_instructions(env):
    accepted = []
    can_accept = False

    def before_drive(cycle, active_env):
        nonlocal can_accept
        can_accept = bool(active_env.backend_to_ibuf_if.decode_can_accept.value)

    def after_drive(cycle, active_env):
        # The monitor records valid slots while stalled as well. Use the input
        # sampled before this edge, before the agent drives the next acceptance.
        if can_accept:
            accepted.extend(
                (item.pc, item.instr, bool(item.is_rvc))
                for item in active_env.monitor.observations[-8:]
                if item.cycle == cycle
            )

    env.register_pre_drive_cycle_observer(before_drive)
    env.register_cycle_observer(after_drive)
    return accepted


def prepare_mmio_lifecycle_stream(env, rng: random.Random, *, first: str):
    """Generate one reset-free stream with bounded, mandatory response scenarios."""
    timing_shapes = []

    def timing():
        if not timing_shapes:
            timing_shapes.extend((short, hold) for short in (False, True) for hold in (0, 1, 2))
            rng.shuffle(timing_shapes)
        short, hold = timing_shapes.pop()
        return {
            "latency": rng.randint(1, 8) if short else rng.randint(9, 24),
            "hold_cycles": 0 if hold == 0 else rng.randint(4, 8) if hold == 1 else rng.randint(12, 24),
        }

    payload_digest = hashlib.sha256()
    images = []
    pages = rng.sample(range(128), 50)

    def image(page):
        return uncache._MMIO_BASE + page * 2 * uncache._SV39_PAGE_SIZE, bytearray(
            uncache._CNOP.to_bytes(2, "little") * uncache._SV39_PAGE_SIZE
        )

    def emit(payload, pc, base, is_rvc, instruction=None):
        raw = instruction
        if raw is None:
            raw = uncache._CNOP if is_rvc else (rng.randrange(1 << 12) << 20) | 0x13
        size = 2 if is_rvc else 4
        offset = pc - base
        payload[offset:offset + size] = raw.to_bytes(size, "little")
        return {
            "pc": pc,
            "instruction": uncache._ADDI_X0_X0_0 if is_rvc else raw,
            "is_rvc": is_rvc,
            "timings": [timing() for _ in range(2 if not is_rvc and pc % 8 == 6 else 1)],
            "delivery_hold_cycles": rng.choice((0, rng.randint(1, 8), rng.randint(12, 24))),
        }

    base, payload = image(pages.pop())
    entry_cancel = emit(payload, base + rng.randrange(0x40, 0x80, 2), base, True)
    offset = rng.randrange(0x100, 0x180, 8) + (6 if first == "rvc" else rng.choice((0, 2, 4, 6)))
    boot = []
    if first in {"rvc", "rvi"}:
        for is_rvc in (first == "rvc", first != "rvc"):
            boot.append(emit(payload, base + offset, base, is_rvc))
            offset += 2 if is_rvc else 4
    else:
        instruction = {"branch": 0x00000263, "jal": uncache._JAL_X0_PLUS_4, "jalr": 0x00008067}[first]
        boot.append(emit(payload, base + offset, base, False, instruction))
        boot[-1]["delivery_hold_cycles"] = 0
    images.append((base, payload))

    faults = ((1, 0), (0, 1), (1, 1))
    modes = [(shape, 0, corrupt, denied, "complete") for shape in ("single_rvc", "single_rvi") for corrupt, denied in faults]
    modes += [("cross_8b", 0, 1, denied, "complete") for denied in (0, 1)]
    modes += [("cross_8b", 1, corrupt, denied, "complete") for corrupt, denied in ((0, 0), *faults)]
    modes += [(shape, 0, 0, 0, "complete") for shape in ("single_rvc", "single_rvi")]
    modes += [("single_rvc", 0, 0, 0, "cancel_commit")]
    count = rng.randint(32, 48)
    choices = []
    pairs = []
    rounds = []
    for _ in range(count):
        if not choices:
            choices.extend(modes)
            rng.shuffle(choices)
        if not pairs:
            pairs.extend((left, right, offset) for left in (False, True) for right in (False, True) for offset in (0, 2, 4, 6))
            rng.shuffle(pairs)
        shape, fault_beat, corrupt, denied, action = choices.pop()
        left, right, offset = pairs.pop()
        base, payload = image(pages.pop())
        pc = base + rng.randrange(0x100, 0x180, 8) + offset
        prefix = []
        for is_rvc in (left, right, *(bool(rng.getrandbits(1)) for _ in range(rng.randint(62, 94)))):
            prefix.append(emit(payload, pc, base, is_rvc))
            pc += 2 if is_rvc else 4
        alignment = 6 if shape == "cross_8b" else rng.choice((0, 2, 4, 6) if shape == "single_rvc" else (0, 2, 4))
        target_pc = pc + (alignment - pc) % 8
        while pc < target_pc:
            prefix.append(emit(payload, pc, base, True))
            pc += 2
        assert pc == target_pc
        target = emit(payload, pc, base, shape == "single_rvc")
        # Source-bound redirects require one live cfVec source. This backend
        # observes held valid slots too, so do not stall these source packets.
        if corrupt or denied:
            target["delivery_hold_cycles"] = 0
        if action == "cancel_commit":
            prefix[-1]["delivery_hold_cycles"] = 0
        rounds.append({
            "shape": shape, "action": action, "fault_beat": fault_beat,
            "fault": {"corrupt": corrupt, "denied": denied},
            "pair": (left, right), "offset": offset,
            "prefix": prefix, "target": target,
            "quiet_cycles": rng.randint(32, 48),
        })
        images.append((base, payload))

    base, payload = image(pages.pop())
    pc = base + rng.randrange(0x100, 0x180, 2)
    finish = []
    for _ in range(rng.randint(8, 12)):
        is_rvc = bool(rng.getrandbits(1))
        finish.append(emit(payload, pc, base, is_rvc))
        pc += 2 if is_rvc else 4
    images.append((base, payload))
    boot_handoff = None
    if first != "jalr":
        last = boot[-1]
        pc = last["pc"] + (2 if last["is_rvc"] else 4)
        boot_handoff = emit(images[0][1], pc, images[0][0], False,
                            encode_jal_x0(rounds[0]["prefix"][0]["pc"] - pc))
        boot_handoff["delivery_hold_cycles"] = 0
    for index, parameters in enumerate(rounds):
        target, fault = parameters["target"], parameters["fault"]
        error = any(fault.values())
        parameters["handoff"] = None
        if parameters["action"] == "complete" and not error:
            pc = target["pc"] + (2 if target["is_rvc"] else 4)
            next_pc = rounds[index + 1]["prefix"][0]["pc"] if index + 1 < len(rounds) else finish[0]["pc"]
            parameters["handoff"] = emit(images[index + 1][1], pc, images[index + 1][0], False,
                                         encode_jal_x0(next_pc - pc))
            parameters["handoff"]["delivery_hold_cycles"] = 0
    for base, payload in images:
        load_mmio_payload(env, bytes(payload), base=base)
        payload_digest.update(payload)
    return {
        "first": first, "entry_cancel": entry_cancel, "boot": boot, "boot_handoff": boot_handoff,
        "rounds": rounds, "finish": finish, "payload_sha256": payload_digest.hexdigest(),
    }


def prepare_mmio_redirect_stream(env, rng: random.Random, *, modes: tuple[str, ...]):
    """Cross redirect windows with recovery alignment and split-instruction shapes."""
    round_count = rng.randint(max(32, len(modes) * 8), 48)
    scenarios = []
    while len(scenarios) < round_count:
        group = [(mode, offset, split) for mode in modes for offset in (0, 2, 4, 6) for split in (False, True)]
        rng.shuffle(group)
        scenarios.extend(group)
    rounds = []
    page_size = uncache._SV39_PAGE_SIZE
    for (mode, alignment, split), page in zip(scenarios, rng.sample(range(128), round_count)):
        base = uncache._MMIO_BASE + page * 2 * page_size
        payload = bytearray(uncache._CNOP.to_bytes(2, "little") * page_size)
        if mode == "page_half":
            source_offset = page_size - 2
        elif mode == "cross_8b":
            source_offset = rng.randrange(0, 0x80, 8) + 6
        else:
            source_offset = rng.randrange(0, 0x80, 2)
        source_pc = base + source_offset
        if mode in {"cross_8b", "page_half"}:
            instruction = (rng.randrange(1 << 12) << 20) | 0x13
            payload[source_offset:source_offset + 4] = instruction.to_bytes(4, "little")
        recovery_offset = rng.randrange(0x200, 0x300, 8) + alignment
        recovery = []
        split_seen = False
        rvi_seen = False
        for index in range(rng.randint(64, 96)):
            if index == 0:
                is_rvc = True
            elif split and not split_seen:
                is_rvc = recovery_offset % 8 != 6
            else:
                is_rvc = rvi_seen and bool(rng.getrandbits(1))
                if not split and recovery_offset % 8 == 6:
                    is_rvc = True
            instruction = uncache._CNOP if is_rvc else (rng.randrange(1 << 12) << 20) | 0x13
            size = 2 if is_rvc else 4
            payload[recovery_offset:recovery_offset + size] = instruction.to_bytes(size, "little")
            recovery.append((base + recovery_offset, uncache._ADDI_X0_X0_0 if is_rvc else instruction, is_rvc))
            split_seen |= not is_rvc and recovery_offset % 8 == 6
            rvi_seen |= not is_rvc
            recovery_offset += size
        load_mmio_payload(env, bytes(payload), base=base)
        parameters = {
            "mode": mode,
            "source_pc": source_pc,
            "first_beat": source_pc & ~7,
            "latency": rng.randint(1, 16) if mode in {"cross_8b", "page_half"} else rng.randint(24, 48),
            "recovery_latency": rng.randint(1, 16),
            "recovery_cross_8b": split,
            "recovery": recovery,
            "payload_sha256": hashlib.sha256(payload).hexdigest(),
        }
        if mode in {"cross_8b", "page_half"}:
            parameters.update(pending_addr=(source_pc & ~7) + 8, hold_cycles=rng.randint(0, 20))
        elif mode in {"before_d", "with_d", "with_finish"}:
            parameters["redirect_lead_cycles"] = (
                0 if mode == "with_finish" else
                2 if mode == "with_d" else rng.randint(3, parameters["latency"] - 2)
            )
        rounds.append(parameters)
    return rounds


def complete_mmio_redirect_recovery(
    env,
    parameters,
    accepted,
    expected,
    *,
    recovery_accept_start=None,
    drain_backend=False,
):
    """Drain recovery instructions and optionally grade only the recovery suffix."""
    agent = env.uncache_agent
    if drain_backend:
        # The pre-redirect phase intentionally held commits to keep the old
        # request pending. Once that proof is complete, recover with the normal
        # backend accepting and draining entries so a long suffix cannot fill
        # IBuffer and stop before all recovery requests are issued.
        env.backend_model.set_can_accept(1)
        release = getattr(env.backend_model, "release_commit_ready_holds", None)
        if callable(release):
            release(min_delay=3, max_delay=10)
        else:
            env.backend_model.commit_min_delay = 3
            env.backend_model.commit_max_delay = 10
    request_before = agent.req_count
    accepted_before = len(accepted) if recovery_accept_start is None else int(recovery_accept_start)
    if recovery_accept_start is None:
        expected.extend(parameters["recovery"])
    recovery_requests = []
    for pc, _, is_rvc in parameters["recovery"]:
        recovery_requests.append(pc & ~7)
        if not is_rvc and pc % 8 == 6:
            recovery_requests.append((pc & ~7) + 8)
    agent.configure(latency=parameters["recovery_latency"])
    agent.set_a_ready(None)
    target_beat = parameters["recovery"][0][0] & ~7
    assert run_until(
        env, lambda: target_beat in agent.request_addrs[request_before:], max_cycles=2000,
    ), parameters
    prefix = agent.request_addrs[request_before:]
    if parameters["mode"] in {"cross_8b", "page_half"}:
        # Redirect invalidates IFU delivery. An entry already holding the old
        # A payload can still drain it once ready is released.
        assert prefix in ([target_beat], [parameters["pending_addr"], target_beat]), parameters
    else:
        assert prefix == [target_beat], parameters
    first_recovery_request = agent.req_count
    for offset in range(1, len(recovery_requests)):
        assert run_until(env, lambda: agent.req_count == first_recovery_request + offset, max_cycles=2000), parameters
    agent.set_a_ready(0)
    assert run_until(env, lambda: agent.resp_count == agent.req_count, max_cycles=512), parameters
    required_accepted = (
        len(expected)
        if recovery_accept_start is None
        else accepted_before + len(parameters["recovery"])
    )
    assert run_until(env, lambda: len(accepted) >= required_accepted, max_cycles=2000), {
        "parameters": parameters,
        "stats": agent.get_stats(),
        "accepted": accepted[-16:],
        "observed": [(item.cycle, item.pc, item.instr, bool(item.is_rvc)) for item in env.monitor.observations[-16:]],
        "errors": env.get_errors(),
    }
    if recovery_accept_start is None:
        assert accepted == expected, {"parameters": parameters, "accepted": accepted[-16:]}
    else:
        from tests.random_case.ifu_bin1103 import check_recovery_accepted
        check_recovery_accepted(
            accepted, parameters["recovery"], start=recovery_accept_start,
        )
    assert agent.req_count == first_recovery_request + len(recovery_requests) - 1, parameters
    assert agent.response_addrs == agent.request_addrs, parameters
    assert agent.request_addrs[first_recovery_request - 1:] == recovery_requests, parameters


def _run_mmio_redirect_cancels_wait_last_commit_before_request(
    env,
    *,
    pc: int,
    target_pc: int,
    latency: int | None = None,
):
    """Redirect a non-first MMIO while it is still commit ordered."""
    if latency is not None:
        env.uncache_agent.configure(latency=latency)
    env.backend_model.set_can_accept(1)
    env.backend_model.commit_min_delay = 1000
    env.backend_model.commit_max_delay = 1000
    env.backend_model.backend_empty_for_dut = lambda: 0
    snapshots = capture_mmio_snapshots(env)
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert _wait_for_req_delta(env, env.uncache_agent)
    assert _wait_for_resp_delta(env, env.uncache_agent)
    assert run_until(
        env,
        lambda: bool(snapshots) and snapshots[-1]["uncache_state"] == uncache._IFU_UNCACHE_WAIT_LAST_COMMIT,
        max_cycles=8000,
    ), {
        "snapshots": snapshots[-64:]
    }

    old_req_count = int(env.uncache_agent.get_stats().get("req_count", 0))
    observations_before_redirect = len(env.monitor.observations)
    source = next(
        entry
        for entry in env.backend_model._cfvec_queue
        if int(entry.pc) == pc
    )
    env.backend_model.inject_redirect_from_cfvec(
        source_pc=int(source.pc),
        source_ftq_flag=int(source.ftq_flag),
        source_ftq_value=int(source.ftq_value),
        source_ftq_offset=int(source.ftq_offset),
        target_pc=target_pc,
        reason="mmio_wait_last_commit_cancel",
        redirect_class=BackendRedirectClass.MEMORY_VIOLATION,
        delay_cycles=0,
    )
    env.step(8)

    assert any(
        sample["uncache_state"] == uncache._IFU_UNCACHE_WAIT_LAST_COMMIT
        and sample["backend_redirect"] == 1
        for sample in snapshots
    ), {"snapshots": snapshots[-64:]}
    assert any(
        sample["uncache_state"] == uncache._IFU_UNCACHE_WAIT_LAST_COMMIT
        and sample["ifu_flush"] == 1
        for sample in snapshots
    ), {"snapshots": snapshots[-64:]}
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == old_req_count

    env.backend_model.backend_empty_for_dut = lambda: 1
    assert uncache._wait_for_request_addr(env, target_pc, max_cycles=8000)
    assert uncache._wait_for_observed_pc(env, target_pc, max_cycles=8000)
    assert not any(
        int(item.pc) == pc
        for item in env.monitor.observations[observations_before_redirect:]
    )
    assert not env.monitor.get_errors()
