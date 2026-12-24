from __future__ import annotations

import random
from dataclasses import replace
from itertools import product
from types import SimpleNamespace

import pytest

from env.core.frontend_env import FrontendEnv
from env.model.golden_trace import GoldenTrace
from env.model.memory_model import MemoryModel
from env.model.page_table_model import PageTableModel
from env.runtime.dut_factory import FakeDUTFrontend
from env.sequences import TranslationScenarioBuilder, TranslationScenarioRandomizer
from env.support import fold_pc, scenario_rng
from env.support.rvc_decoder import expand_rvc
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.instructions import encode_jal_x0
from tests.py.support.translation_context_switch import (
    same_vpn_context_scenarios,
    satp_switch_scenarios,
)
from tests.py.support.translation_scenarios import FAULT_NOP_PAYLOAD, randomize_translation_fault_entry
from tests.py.bpu.support import jal_forward_program, make_branch_position_plan
from tests.py.bpu.test_multi_branch import _make_multi_segment_program
from tests.py.ifu.support import exception_entry
from tests.py.mmio.support import (
    mmio_non_crossing_rvi_stream,
    prepare_mmio_cnop_stream,
    prepare_mmio_cross_beat_stream,
    prepare_mmio_lifecycle_stream,
    prepare_mmio_page_tail_stream,
    prepare_mmio_redirect_stream,
    prepare_non_crossing_rvi_offsets,
)
from tests.py.translation.support import (
    _sfence_stage_scenario,
    make_translation_delivery_scenario,
    randomize_gstage_entry,
    randomize_permission_entry,
    randomize_translation_layout,
)
from tests.py.uncache.support import (
    make_nc_mixed_program,
    prepare_sv39_cfi_stream,
    prepare_sv39_dual_stream,
    sv39_layout_entry,
)
from tests.py.vtype.support import make_vtype_followup_program, make_vtype_stream_program, vtype_entry
from tests.py.mmio.test_mmio_fetch_flow_control import _prepare_random_flow_stream
from tests.py.translation.test_address_translation_fault import _FAULT_CASES
from tests.py.translation.test_address_translation_normal import (
    _NORMAL_CASES,
    _randomize_normal_ptw_timing,
)
from tests.py.translation.test_address_translation_pte_permission import _PTE_PERMISSION_CASES
from tests.py.translation.test_address_translation_ptw_timing import (
    _TIMING_CASES,
    _randomize_ptw_timing,
)
from tests.py.translation.test_gstage_faults import _PROVENANCE_CASES
from tests.py.translation.test_instruction_fetch_permission_boundary import (
    _PERMISSION_CASES,
    _PMP_LOCK_MODE_CASES,
)


def test_branch_position_plan_keeps_cfi_types_and_transitions() -> None:
    plans = set()
    for seed in (*range(16), 559):
        for program_size, stride in product((64, 96, 128), range(2, 6)):
            plan = make_branch_position_plan(random.Random(seed), program_size, stride)
            assert plan == make_branch_position_plan(random.Random(seed), program_size, stride)
            assert [position for position, _ in plan] == list(range(0, program_size // 2, stride))
            order = [kind for _, kind in plan]
            assert set(order) == {"jal", "beq"}
            assert set(product(("jal", "beq"), repeat=2)).issubset(zip(order, order[1:]))
            plans.add(tuple(plan))
    assert len(plans) > 12


def test_branch_segments_keep_reachable_taken_and_not_taken_paths() -> None:
    for seed in (0, 1, 559, 0x5A390001):
        for program_size, segment_count in product((1024, 1280, 1536), range(3, 7)):
            generated = _make_multi_segment_program(random.Random(seed), program_size, segment_count)
            assert generated == _make_multi_segment_program(random.Random(seed), program_size, segment_count)
            program, parameters, beqs, bnes = generated
            assert len(program) == program_size
            memory = MemoryModel()
            base = 0x8000_0000
            memory.load_bin(b"".join(word.to_bytes(4, "little") for word in program), base)
            entries = GoldenTrace.from_memory(memory, base, len(program)).entries
            assert beqs == sum(entry.instr & 0x707F == 0x63 for entry in entries)
            assert bnes == sum(entry.instr & 0x707F == 0x1063 for entry in entries)
            segment_length = program_size // segment_count
            for index, settings in enumerate(parameters):
                start = index * segment_length
                segment = entries[start:start + segment_length]
                assert set(settings["entry_branches"]) == {"beq", "bne"}
                assert {entry.instr >> 12 & 7 for entry in segment[:2]} == {0, 1}
                for entry in segment[:-1]:
                    if entry.kind == "branch":
                        assert entry.instr >> 15 & 0x3FF == 0
                        assert entry.pc < entry.target_pc < segment[-1].pc
                assert all(entry.kind == "branch" and entry.target_pc == entry.pc + 4 for entry in segment[:2])
                assert segment[-1].kind == "jump"
                target = (index + 1) * segment_length if index + 1 < segment_count else 0
                assert segment[-1].target_pc == base + target * 4


def test_non_crossing_rvi_entries_keep_all_offsets_and_replay() -> None:
    entries = set()
    orders = set()
    for seed in range(16):
        memory = MemoryModel()
        env = SimpleNamespace(memory=memory, load_program=memory.load_bin)
        pcs = prepare_non_crossing_rvi_offsets(env, random.Random(seed))
        repeat_memory = MemoryModel()
        repeat = SimpleNamespace(memory=repeat_memory, load_program=repeat_memory.load_bin)
        assert pcs == prepare_non_crossing_rvi_offsets(repeat, random.Random(seed))
        assert {pc % 8 for pc in pcs} == {0, 2, 4}
        assert len({pc // 8 for pc in pcs}) == 3
        for pc in pcs:
            assert memory.read_u32(pc) == uncache._ADDI_X0_X0_0
            assert memory.is_mmio(pc) and pc % 8 + 4 <= 8
        entries.add(pcs)
        orders.add(tuple(pc % 8 for pc in pcs))
    assert len(entries) == 16 and len(orders) > 1


def test_mmio_non_crossing_rvi_stream_links_random_pages() -> None:
    beat_bytes = uncache._UNCACHE_BEAT_BYTES
    page_size = uncache._SV39_PAGE_SIZE
    page_counts, target_counts, target_offsets, jump_offsets = set(), set(), set(), set()
    uneven_split = False
    for seed in range(32):
        images, trace = mmio_non_crossing_rvi_stream(random.Random(seed))
        assert (images, trace) == mmio_non_crossing_rvi_stream(random.Random(seed))
        pages = [image.base_addr // page_size for image in images]
        assert 8 <= len(images) == len(set(pages)) <= 12
        page_counts.add(len(images))
        memory = MemoryModel()
        for image in images:
            assert image.base_addr % page_size + len(image.payload) <= page_size
            memory.load_bin(image.payload, image.base_addr)
        jumps = []
        for index, entry in enumerate(trace):
            source = GoldenTrace.from_memory(memory, entry.pc, 1).entries[0]
            assert (source.instr, source.size, source.kind, source.target_pc) == (
                entry.instr, entry.size, entry.kind, entry.target_pc,
            )
            if source.kind == "jump":
                assert source.instr & 0xFFF == 0x06F  # JAL x0
                assert entry.target_pc == trace[index + 1].pc
                assert entry.pc // page_size != entry.target_pc // page_size
                jumps.append(entry)
                jump_offsets.add(entry.pc % beat_bytes)
            elif index + 1 < len(trace):
                assert trace[index + 1].pc == entry.pc + entry.size
            if entry.size == 4:
                assert entry.pc % beat_bytes in (0, 2, 4)
        assert len(jumps) == len(images) - 1
        assert [trace[0].pc // page_size, *(entry.target_pc // page_size for entry in jumps)] == pages
        page_targets = []
        for image in images:
            pcs = [
                entry.pc for entry in trace
                if entry.size == 4 and entry.kind == "normal" and entry.pc // page_size == image.base_addr // page_size
            ]
            assert pcs
            first_beat = image.base_addr // beat_bytes
            assert [pc // beat_bytes for pc in pcs] == list(range(first_beat, first_beat + len(pcs)))
            target_offsets.update(pc % beat_bytes for pc in pcs)
            page_targets.append(len(pcs))
        assert all(256 <= count <= 384 for count in page_targets)
        assert 2048 <= sum(page_targets) <= 4608
        target_counts.add(sum(page_targets))
        uneven_split |= max(page_targets) - min(page_targets) > 1
    assert len(page_counts) > 1 and len(target_counts) > 1
    assert target_offsets == jump_offsets == {0, 2, 4}
    assert uneven_split


def test_mmio_flow_stream_preserves_single_beat_requests_and_seed(monkeypatch) -> None:
    signatures = set()
    for initial_gate in ("ibuffer", "backend", "accept_fall"):
        scenario_label = f"gate/{initial_gate}"
        for seed in range(16):
            monkeypatch.setenv("TB_SEED", str(seed))

            def generate():
                memory = MemoryModel()
                env = SimpleNamespace(memory=memory, load_program=memory.load_bin)
                expected, rounds = _prepare_random_flow_stream(env, scenario_label, initial_gate=initial_gate)
                return env, expected, rounds

            env, expected, rounds = generate()
            repeat, repeat_expected, repeat_rounds = generate()
            assert (expected, rounds) == (repeat_expected, repeat_rounds)
            assert env.random_scenario_records == repeat.random_scenario_records
            assert 32 <= len(rounds) <= 48
            assert len(expected) == sum(p["instructions"] for p in rounds) + 1 >= 2049
            assert rounds[0]["gate"] == initial_gate
            assert all(64 <= p["instructions"] <= 96 and 1 <= p["stream_latency"] <= 8 for p in rounds)
            assert {is_rvc for _, _, is_rvc in expected} == {False, True}
            trace = GoldenTrace.from_memory(env.memory, expected[0][0], len(expected)).entries
            for entry, (pc, instruction, is_rvc) in zip(trace, expected):
                size = 2 if is_rvc else 4
                assert entry.pc == pc and entry.size == size
                assert entry.instr == (uncache._CNOP if is_rvc else instruction)
                assert pc % 8 + size <= 8
                assert env.memory.is_mmio(pc)
            assert all(1 <= p["latency"] <= 48 and (1 <= p["hold_cycles"] <= 16 or 48 <= p["hold_cycles"] <= 80)
                       for p in rounds)
            assert all(p["latency"] >= 24 for p in rounds if p["gate"] == "accept_fall")
            for gate in ("ibuffer", "backend"):
                assert {(p["latency"] <= 8, p["hold_cycles"] <= 16) for p in rounds if p["gate"] == gate} == {
                    (False, False), (False, True), (True, False), (True, True),
                }
            assert {p["hold_cycles"] <= 16 for p in rounds if p["gate"] == "accept_fall"} == {False, True}
            signatures.add(env.random_scenario_records[0]["parameters_sha256"])
    assert len(signatures) == 48


@pytest.mark.parametrize("first", ("rvc", "rvi", "branch", "jal", "jalr"))
def test_mmio_lifecycle_stream_preserves_stages_boundaries_and_data(first) -> None:
    signatures = set()
    for seed in range(16):
        memory = MemoryModel()
        env = SimpleNamespace(memory=memory, load_program=memory.load_bin)
        plan = prepare_mmio_lifecycle_stream(env, random.Random(seed), first=first)
        repeat_memory = MemoryModel()
        repeat = SimpleNamespace(memory=repeat_memory, load_program=repeat_memory.load_bin)
        assert plan == prepare_mmio_lifecycle_stream(repeat, random.Random(seed), first=first)
        rounds = plan["rounds"]
        assert 32 <= len(rounds) <= 48
        assert plan["boot"][0]["is_rvc"] is (first == "rvc")
        if first == "rvc":
            assert plan["boot"][0]["pc"] % 8 == 6
        if first in {"rvc", "rvi"}:
            assert plan["boot"][1]["is_rvc"] is (first == "rvi")
        assert {(tuple(p["pair"]), p["offset"]) for p in rounds[:16]} == {
            ((left, right), offset) for left in (False, True) for right in (False, True) for offset in (0, 2, 4, 6)
        }
        modes = {(p["shape"], p["fault_beat"], p["fault"]["corrupt"], p["fault"]["denied"], p["action"]) for p in rounds}
        for shape in ("single_rvc", "single_rvi"):
            assert all((shape, 0, corrupt, denied, "complete") in modes for corrupt, denied in ((1, 0), (0, 1), (1, 1)))
        assert all(("cross_8b", 0, 1, denied, "complete") in modes for denied in (0, 1))
        assert all(("cross_8b", 1, corrupt, denied, "complete") in modes for corrupt, denied in ((0, 0), (1, 0), (0, 1), (1, 1)))
        assert {p["action"] for p in rounds} == {"complete", "cancel_commit"}
        assert plan["entry_cancel"]["is_rvc"]
        instructions = [plan["entry_cancel"], *plan["boot"], *plan["finish"]]
        if first == "jalr":
            assert plan["boot_handoff"] is None
        else:
            entry = plan["boot_handoff"]
            jump = GoldenTrace.from_memory(memory, entry["pc"], 1).entries[0]
            assert jump.kind == "jump" and jump.target_pc == rounds[0]["prefix"][0]["pc"]
            instructions.append(entry)
        pages = set()
        for round_index, parameters in enumerate(rounds):
            prefix, target = parameters["prefix"], parameters["target"]
            assert 64 <= len(prefix)
            assert (prefix[0]["is_rvc"], prefix[1]["is_rvc"]) == parameters["pair"]
            assert prefix[0]["pc"] % 8 == parameters["offset"]
            for left, right in zip(prefix, [*prefix[1:], target]):
                assert right["pc"] == left["pc"] + (2 if left["is_rvc"] else 4)
            pc = target["pc"]
            if parameters["action"] == "cancel_commit":
                assert prefix[-1]["delivery_hold_cycles"] == 0
            if any(parameters["fault"].values()):
                assert target["delivery_hold_cycles"] == 0
            if parameters["shape"] == "cross_8b":
                assert pc % 8 == 6 and pc % 4096 < 4094 and not target["is_rvc"]
            else:
                assert target["is_rvc"] is (parameters["shape"] == "single_rvc")
                assert pc % 8 + (2 if target["is_rvc"] else 4) <= 8
            region = prefix[0]["pc"] // 8192
            assert region not in pages
            pages.add(region)
            instructions.extend((*prefix, target))
            error = any(parameters["fault"].values())
            if parameters["action"] == "complete" and not error:
                entry = parameters["handoff"]
                jump = GoldenTrace.from_memory(memory, entry["pc"], 1).entries[0]
                target_pc = rounds[round_index + 1]["prefix"][0]["pc"] if round_index + 1 < len(rounds) else plan["finish"][0]["pc"]
                assert jump.kind == "jump" and jump.target_pc == target_pc
                assert entry["pc"] == pc + (2 if target["is_rvc"] else 4)
                assert entry["delivery_hold_cycles"] == 0
                instructions.append(entry)
            else:
                assert parameters["handoff"] is None
        timing_classes = set()
        for instruction in instructions:
            pc, is_rvc = instruction["pc"], instruction["is_rvc"]
            entry = GoldenTrace.from_memory(memory, pc, 1).entries[0]
            assert (entry.size, entry.instr) == (2 if is_rvc else 4, uncache._CNOP if is_rvc else instruction["instruction"])
            assert memory.is_mmio(pc) and memory.is_mmio(pc + entry.size - 1)
            assert len(instruction["timings"]) == (2 if not is_rvc and pc % 8 == 6 else 1)
            for timing in instruction["timings"]:
                assert 1 <= timing["latency"] <= 24
                hold = timing["hold_cycles"]
                assert hold == 0 or 4 <= hold <= 8 or 12 <= hold <= 24
                timing_classes.add((timing["latency"] <= 8, 0 if hold == 0 else 1 if hold <= 8 else 2))
        assert timing_classes == {(short, hold) for short in (False, True) for hold in (0, 1, 2)}
        signatures.add(plan["payload_sha256"])
    assert len(signatures) == 16


@pytest.mark.parametrize(
    "modes",
    (("cross_8b", "page_half"), ("refill_req", "before_d", "with_d", "send_resp", "with_finish")),
    ids=("pending-half-redirect", "response-handoff"),
)
def test_mmio_redirect_stream_preserves_source_boundaries_and_recovery(modes) -> None:
    signatures = set()
    for seed in range(16):
        memory = MemoryModel()
        env = SimpleNamespace(memory=memory, load_program=memory.load_bin)
        rounds = prepare_mmio_redirect_stream(env, random.Random(seed), modes=modes)
        repeat_memory = MemoryModel()
        repeat_env = SimpleNamespace(memory=repeat_memory, load_program=repeat_memory.load_bin)
        assert rounds == prepare_mmio_redirect_stream(repeat_env, random.Random(seed), modes=modes)
        assert max(32, len(modes) * 8) <= len(rounds) <= 48
        combinations = {
            (parameters["mode"], parameters["recovery"][0][0] % 8, parameters["recovery_cross_8b"])
            for parameters in rounds[:len(modes) * 8]
        }
        assert combinations == {
            (mode, offset, split) for mode in modes for offset in (0, 2, 4, 6) for split in (False, True)
        }
        regions = set()
        for parameters in rounds:
            source_pc = parameters["source_pc"]
            region = (source_pc - uncache._MMIO_BASE) // (2 * uncache._SV39_PAGE_SIZE)
            assert region not in regions
            regions.add(region)
            assert parameters["first_beat"] == source_pc & ~7
            if parameters["mode"] in {"cross_8b", "page_half"}:
                source = GoldenTrace.from_memory(memory, source_pc, 1).entries[0]
                assert source.size == 4 and source.instr & 0xFFFFF == 0x13
                assert source_pc % 8 == 6 and parameters["pending_addr"] == source_pc + 2
                assert (source_pc % 4096 == 4094) == (parameters["mode"] == "page_half")
                assert 0 <= parameters["hold_cycles"] <= 20
            elif parameters["mode"] in {"before_d", "with_d"}:
                lead = parameters["redirect_lead_cycles"]
                assert lead == 2 if parameters["mode"] == "with_d" else 3 <= lead <= parameters["latency"] - 2
            elif parameters["mode"] == "with_finish":
                assert parameters["redirect_lead_cycles"] == 0
            recovery = parameters["recovery"]
            assert 64 <= len(recovery) <= 96
            assert {is_rvc for _, _, is_rvc in recovery} == {False, True}
            assert parameters["recovery_cross_8b"] == any(not is_rvc and pc % 8 == 6 for pc, _, is_rvc in recovery)
            trace = GoldenTrace.from_memory(memory, recovery[0][0], len(recovery)).entries
            for instruction, (pc, instr, is_rvc) in zip(trace, recovery):
                assert (instruction.pc, instruction.size) == (pc, 2 if is_rvc else 4)
                assert instruction.instr == (uncache._CNOP if is_rvc else instr)
                assert pc % 4096 + instruction.size <= 4096
                assert source_pc != pc and memory.is_mmio(pc)
                assert (pc - uncache._MMIO_BASE) // 8192 == region
            signatures.add((source_pc, tuple(recovery)))
    assert len(signatures) > 48


def test_mmio_stream_entry_loads_original_payload_at_selected_pc() -> None:
    cnop = uncache._CNOP.to_bytes(2, "little")
    expected = cnop * 256

    def load(seed: int) -> int:
        programs = []
        env = SimpleNamespace(
            memory=SimpleNamespace(mmio_ranges=[]),
            load_program=lambda payload, base: programs.append((payload, base)),
        )
        rng = random.Random(seed)
        pc = prepare_mmio_cnop_stream(env, rng)
        assert pc % 64 == 0
        assert uncache._MMIO_BASE <= pc <= uncache._MMIO_BASE + 0x1000 - len(expected)
        assert programs == [(expected, pc)]
        assert env.memory.mmio_ranges == [(pc, pc + len(expected))]
        return pc

    entries = [load(seed) for seed in range(20)]
    assert entries[0] == load(0)
    assert len(set(entries)) > 1


@pytest.mark.parametrize("tail", ("beat-rvi", "page-rvi", "page-rvc"))
def test_mmio_tail_stream_moves_payload_and_preserves_boundary(tail: str) -> None:
    pcs = set()
    for seed in range(16):
        programs = []
        env = SimpleNamespace(
            memory=SimpleNamespace(mmio_ranges=[]),
            load_program=lambda payload, base: programs.append((payload, base)),
        )
        rng = random.Random(seed)
        if tail == "beat-rvi":
            pc, base = prepare_mmio_cross_beat_stream(env, rng)
            assert pc == base + 6 and base % 64 == 0
            assert len(programs[0][0]) > 0x100  # Redirect target is in the same image.
        else:
            pc = prepare_mmio_page_tail_stream(env, rng, is_rvc=tail == "page-rvc")
            base = pc & ~0xFFF
            assert pc == base + 0xFFE and (base - uncache._MMIO_BASE) % 0x8000 == 0
        ((payload, load_base),) = programs
        assert load_base == base
        assert env.memory.mmio_ranges == [(base, base + len(payload))]
        offset = pc - base
        if tail == "page-rvc":
            assert payload[offset:offset + 4] == uncache._CNOP.to_bytes(2, "little") * 2
        else:
            assert payload[offset:offset + 4] == uncache._ADDI_X0_X0_0.to_bytes(4, "little")
        pcs.add(pc)
    assert len(pcs) > 1


def test_sv39_dual_stream_keeps_relative_mappings_and_pma_window() -> None:
    pcs = set()
    for seed in range(16):
        programs = []
        env = SimpleNamespace(
            page_table=PageTableModel(mode="sv39"),
            ptw_agent=SimpleNamespace(configure=lambda **kwargs: None),
            load_program=lambda payload, base: programs.append((payload, base)),
        )
        entry = sv39_layout_entry(random.Random(seed))
        expected, cacheable_pcs = prepare_sv39_dual_stream(env, entry)
        assert entry.va % 0x8000 == 0
        assert [pc + 0x2000 for pc, _, _ in expected] == cacheable_pcs
        assert expected[0][0] == entry.va
        assert programs == [(programs[0][0], entry.pa), (programs[0][0], entry.pa + 0x1000)]
        assert (entry.pa & ~0x3FFF) <= entry.pa < entry.pa + 0x2000 <= (entry.pa & ~0x3FFF) + 0x4000
        for va, pa, pbmt in ((entry.va, entry.pa, uncache._PBMT_NC),
                             (entry.va + 0x2000, entry.pa + 0x1000, uncache._PBMT_PMA)):
            pte = env.page_table.pte_map[va >> 12]
            assert (pte.ppn, pte.pbmt, pte.x) == (pa >> 12, pbmt, 1)
        pcs.add(entry.va)
    assert len(pcs) > 1


def test_translation_delivery_keeps_probe_and_replays_checked_program() -> None:
    signatures = set()
    outcomes = set()
    for seed in range(8):
        originals = TranslationScenarioRandomizer(seed).generate(6)
        for item in originals:
            original = item.scenario
            env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
            probe = TranslationScenarioBuilder(env).build(original)
            outcomes.update(outcome["outcome"] for outcome in probe.expected_page_outcomes)
            stream, expected, holds = make_translation_delivery_scenario(original, random.Random(seed))
            assert (stream, expected, holds) == make_translation_delivery_scenario(original, random.Random(seed))
            state = TranslationScenarioBuilder(env).build(stream)
            assert all(outcome["ok"] and outcome["expected_path"] == "cacheable"
                       for outcome in state.expected_page_outcomes)
            assert (stream.mode, stream.stage2_mode, stream.s2xlate, stream.priv_imode, stream.priv_virt,
                    stream.s1_pte.level, stream.s2_pte.level, stream.va, stream.pa, stream.gpa) == (
                original.mode, original.stage2_mode, original.s2xlate, original.priv_imode, original.priv_virt,
                original.s1_pte.level, original.s2_pte.level, original.va, original.pa, original.gpa,
            )
            assert bool(stream.s1_sector_lanes) == bool(original.s1_sector_lanes)
            trace = GoldenTrace.from_memory(env.memory, stream.pa, len(expected)).entries
            assert [(entry.pc + stream.va - stream.pa,
                     expand_rvc(entry.instr) if entry.size == 2 else entry.instr, entry.size == 2)
                    for entry in trace] == expected
            assert 2048 <= len(expected) <= 3072
            assert sum(entry.size for entry in trace) == len(stream.payload)
            assert trace[-1].kind == "jump" and trace[-1].target_pc == trace[-1].pc
            lengths = [rvc for _, _, rvc in expected]
            assert set(zip(lengths, lengths[1:])) == {(False, False), (False, True), (True, False), (True, True)}
            assert holds and [hold["after_instructions"] for hold in holds] == sorted(
                {hold["after_instructions"] for hold in holds}
            )
            assert all(0 < hold["after_instructions"] < len(expected) and 1 <= hold["cycles"] <= 12
                       for hold in holds)
            signatures.add(stream.payload)
        assert originals == TranslationScenarioRandomizer(seed).generate(6)
    assert len(signatures) == 8
    assert {"instruction_page_fault", "instruction_guest_page_fault", "instruction_access_fault"} <= outcomes


def test_generated_translation_layout_keeps_scenario_constraints(monkeypatch) -> None:
    generated = TranslationScenarioRandomizer(0x5A390001).generate(6)
    for ordinal, item in enumerate(generated):
        original = item.scenario
        stride = 0x20_0000 if TranslationScenarioRandomizer.kind_for_ordinal(ordinal) == "superpage" else 0x8000
        pcs = set()
        for seed in range(1, 9):
            monkeypatch.setenv("TB_SEED", str(seed))
            kwargs = {"scenario_label": f"generated/{ordinal}/pc", "stride": stride}
            scenario = randomize_translation_layout(SimpleNamespace(), original, **kwargs)
            assert scenario == randomize_translation_layout(SimpleNamespace(), original, **kwargs)
            delta = scenario.va - original.va
            assert scenario.pa - original.pa == delta and delta % stride == 0
            assert scenario.payload == original.payload and scenario.page_count == original.page_count
            assert scenario.gpa == (None if original.gpa is None else original.gpa + delta)
            assert scenario.s1_sector_lanes == tuple(
                replace(lane, ppn=lane.ppn + (delta >> 12)) for lane in original.s1_sector_lanes
            )
            assert scenario.permission_probes == tuple(
                replace(probe, va=probe.va + delta) for probe in original.permission_probes
            )
            for items in ("pmp_entries", "pma_entries"):
                assert getattr(scenario, items) == tuple(
                    replace(entry, addr=entry.addr + delta) for entry in getattr(original, items)
                )
            pcs.add(scenario.va)
        assert len(pcs) > 1


def test_sv39_cfi_stream_moves_payload_and_page_table_with_pc() -> None:
    for pbmt, instr_count in ((uncache._PBMT_IO, 256), (uncache._PBMT_NC, 4096)):
        _check_sv39_cfi_stream_moves_payload_and_page_table_with_pc(pbmt, instr_count)


def _check_sv39_cfi_stream_moves_payload_and_page_table_with_pc(pbmt: int, instr_count: int) -> None:
    def prepare(seed: int | None):
        programs = []
        env = SimpleNamespace(
            memory=SimpleNamespace(mmio_ranges=[]),
            page_table=PageTableModel(mode="sv39"),
            ptw_agent=SimpleNamespace(configure=lambda **kwargs: None),
            load_program=lambda payload, base: programs.append((payload, base)),
        )
        if seed is None:
            expected, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
                env, vaddr=uncache._NORMAL_BASE, paddr=uncache._NORMAL_PHYS_BASE,
                pbmt=pbmt, instr_count=instr_count,
            )
        else:
            expected, mapping = prepare_sv39_cfi_stream(
                env, random.Random(seed), pbmt=pbmt, instr_count=instr_count,
            )
        return expected, mapping, programs, env.page_table.pte_map

    original_expected, original, original_programs, _ = prepare(None)
    starts = set()
    for seed in range(16):
        expected, mapping, programs, pt = prepare(seed)
        delta = mapping.vaddr - original.vaddr
        assert delta % 0x8000 == 0
        assert mapping.paddr - original.paddr == delta
        assert expected == [(pc + delta, instr, is_rvc) for pc, instr, is_rvc in original_expected]
        assert programs == [(payload, pa + delta) for payload, pa in original_programs]
        pmp_base = mapping.paddr & ~0x3FFF
        assert pmp_base <= mapping.paddr < mapping.paddr + mapping.size <= pmp_base + 0x4000
        for page_index, pa in enumerate(mapping.paddr_pages):
            pte = pt[(mapping.vaddr >> 12) + page_index]
            assert (pte.ppn, pte.pbmt, pte.x) == (pa >> 12, pbmt, 1)
        starts.add(mapping.vaddr)
    assert len(starts) > 1
    assert prepare(0)[1] == prepare(0)[1]


def test_nc_mixed_program_preserves_length_transitions_and_encoding() -> None:
    programs = set()
    for seed in range(16):
        payload, expected = make_nc_mixed_program(random.Random(seed))
        assert (payload, expected) == make_nc_mixed_program(random.Random(seed))
        assert 2048 <= len(expected) <= 3072
        assert {pair for pair in zip(
            (item[2] for item in expected), (item[2] for item in expected[1:]),
        )} == {(left, right) for left in (False, True) for right in (False, True)}
        offset = 0
        for pc, instruction, is_rvc in expected:
            assert pc == offset
            size = 2 if is_rvc else 4
            raw = int.from_bytes(payload[pc:pc + size], "little")
            if is_rvc:
                assert raw & 0xE003 == 1
                rd = (raw >> 7) & 31
                assert instruction == (((raw >> 2) & 31) << 20) | (rd << 15) | (rd << 7) | 0x13
            else:
                assert raw == instruction and raw & 0xFFFFF == 0x13
            offset += size
        assert payload[offset:] == b"\x01\x00" * 128
        assert 2 <= (len(payload) + 4095) // 4096 <= 4
        programs.add(payload)
    assert len(programs) == 16


def test_forward_jal_program_follows_randomized_start_pc() -> None:
    entries = [jal_forward_program(random.Random(seed)) for seed in range(20)]
    assert entries[0] == jal_forward_program(random.Random(0))
    assert len({placement.pc for placement, _, _ in entries}) > 1
    for placement, payload, target_pc in entries:
        assert placement.pc == placement.pa
        assert placement.pc % 64 == 0
        assert placement.pc % 0x1000 + len(payload) <= 0x1000
        assert 8 <= target_pc - placement.pc <= 64
        assert int.from_bytes(payload[:4], "little") == encode_jal_x0(target_pc - placement.pc)


def test_vtype_entry_is_reproducible_and_keeps_program_offsets(monkeypatch) -> None:
    entries = set()
    folded_pcs = set()
    for seed in range(1, 17):
        monkeypatch.setenv("TB_SEED", str(seed))
        env = SimpleNamespace()
        base = vtype_entry(env, "instruction_order/plain_vsetvl_plain/0")
        assert base == vtype_entry(SimpleNamespace(), "instruction_order/plain_vsetvl_plain/0")
        assert 0x80000000 <= base < 0x80020000
        assert base % 0x1000 == 0
        assert env.random_scenario_records[0]["parameters"] == {"pc": base, "pa": base}
        assert (base + 4 * 17) % 64 == 4
        folded_pcs.add(fold_pc(base + 4 * 17 - 8))
        assert base + 4 * (256 + 16 + 33 + 1024) < 0x80024000
        entries.add(base)
    assert len(entries) > 1
    assert len(folded_pcs) > 1


def test_vtype_stream_preserves_configuration_transitions_and_seed() -> None:
    programs = set()
    kinds = {"vsetvli", "vsetivli", "vsetvli_reserved", "vsetivli_reserved"}
    for seed in range(16):
        program, cases = make_vtype_stream_program(random.Random(seed))
        assert (program, cases) == make_vtype_stream_program(random.Random(seed))
        assert len(program) >= 2048 and 1056 <= len(cases) <= 1568
        assert {(left, right) for left in kinds for right in kinds} <= set(zip(cases, cases[1:]))
        observed, gaps = [], []
        gap = 0
        for instr in program:
            if instr == 0x13:
                gap += 1
                continue
            assert instr & 0x707F == 0x7057
            assert (instr >> 7) & 31 and (instr >> 15) & 31
            kind = "vsetivli" if instr >> 31 else "vsetvli"
            kind += "_reserved" if instr & (1 << 28) else ""
            observed.append(kind)
            if len(observed) > 1:
                gaps.append(gap)
            gap = 0
        assert observed == cases and set(gaps) == set(range(6))
        programs.add(tuple(program))
    assert len(programs) == 16


def test_vtype_followup_keeps_all_configurations_and_replays() -> None:
    programs = set()
    for seed in range(16):
        program = make_vtype_followup_program(random.Random(seed))
        assert program == make_vtype_followup_program(random.Random(seed))
        assert 33 <= len(program) <= 49 and program[-1] == 0x13
        assert {(bool(instr >> 31), (instr >> 20) & 0x3FF) for instr in program[:-1]} == {
            (immediate, setting) for immediate in (False, True) for setting in (0xD0, 0x49, 0x9A, 0x149)
        }
        assert all(instr & 0x707F == 0x7057 and (instr >> 7) & 31 != 0 for instr in program[:-1])
        programs.add(tuple(program))
    assert len(programs) == 16


@pytest.mark.parametrize(
    "kind,offset", (("cross64", 0x3E), ("illegal_rvc", 0x3E), ("trigger", 0)),
    ids=("cross-cacheline-rvi", "illegal-rvc-before-cacheline", "execute-trigger"),
)
def test_exception_entry_preserves_instruction_boundary(kind: str, offset: int) -> None:
    entries = [exception_entry(random.Random(seed), kind) for seed in range(20)]
    assert entries[0] == exception_entry(random.Random(0), kind)
    assert len({entry.pc for entry in entries}) > 1
    for entry in entries:
        assert entry.pa == entry.pc
        assert entry.pc & 0xFFF == offset
        assert entry.memory.pma_cacheable
        if kind == "cross64":
            assert (entry.pc & 0x3F) + 4 > 0x40
        elif kind == "illegal_rvc":
            assert (entry.pc + 2) & 0x3F == 0


def _relocation_cases(cases):
    # Translation faults and permissions with the same layout exercise the same address updates.
    layouts = {}
    for case in cases:
        scenario = case.values[0]
        layout = (
            scenario.va % 0x8000, scenario.pa - scenario.va, scenario.page_count,
            scenario.gpa is not None, scenario.ptw_req_ready_strategy,
            len(scenario.pmp_entries), len(scenario.pma_entries), len(scenario.s1_sector_lanes),
        )
        layouts.setdefault(layout, case)
    return tuple(layouts.values())


@pytest.mark.parametrize("original,expected_fault", _relocation_cases((*_FAULT_CASES, *_PTE_PERMISSION_CASES)))
def test_translation_fault_entry_keeps_fault_and_mapping(original, expected_fault, monkeypatch) -> None:
    entries = set()
    group = "pte-permission" if original.scenario_id.startswith("translation-pte-") else "fault"
    scenario_label = f"{group}/{original.scenario_id}"
    for seed in range(1, 5):
        monkeypatch.setenv("TB_SEED", str(seed))
        env = SimpleNamespace()
        scenario = randomize_translation_fault_entry(
            env,
            original,
            scenario_label=scenario_label,
            expected_fault=expected_fault,
        )
        assert scenario == randomize_translation_fault_entry(
            SimpleNamespace(),
            original,
            scenario_label=scenario_label,
            expected_fault=expected_fault,
        )
        assert scenario.expected_path == original.expected_path == "fault"
        assert scenario.expected_result == original.expected_result
        assert (scenario.s1_pf, scenario.s2_gpf, scenario.s1_pte.pbmt) == (
            original.s1_pf, original.s2_gpf, original.s1_pte.pbmt,
        )
        assert scenario.payload == FAULT_NOP_PAYLOAD
        assert scenario.page_count == 2
        assert (scenario.va & 0xFFF) == 0xF00
        assert (scenario.va & 0xFFF) + len(scenario.payload) > 0x1000
        assert scenario.pa - scenario.va == 0x20_0000
        assert scenario.gpa == (scenario.va + 0x40_0000 if original.gpa is not None else None)
        assert (scenario.va >> 12) & 0x1FF < 511
        assert (scenario.va >> 12) & 1 == 0
        assert scenario.pmp_entries == tuple(
            replace(item, addr=item.addr + scenario.pa - original.pa)
            for item in original.pmp_entries
        )
        assert scenario.pma_entries == tuple(
            replace(item, addr=item.addr + scenario.pa - original.pa)
            for item in original.pma_entries
        )
        assert all(item.addr <= scenario.pa and scenario.pa + len(scenario.payload) <= item.addr + item.size
                   for item in (*scenario.pmp_entries, *scenario.pma_entries))
        assert env.random_scenario_records[0]["parameters"]["va"] == scenario.va
        assert env.random_scenario_records[0]["parameters"]["gpa"] == scenario.gpa
        entries.add(scenario.va)
    assert len(entries) > 1


def test_satp_switch_pair_tracks_entry_mapping_and_permissions(monkeypatch) -> None:
    entries = set()
    for seed in range(1, 9):
        monkeypatch.setenv("TB_SEED", str(seed))
        env = SimpleNamespace()
        old, new = satp_switch_scenarios(env)
        assert (old, new) == satp_switch_scenarios(SimpleNamespace())
        assert (new.va - old.va, new.pa - old.pa) == (0x2000, 0x2000)
        assert old.va & 0x3FFF == 0xF00
        assert old.pa - old.va == 0x20_0000
        assert old.payload == new.payload
        assert old.satp_asid == old.s1_pte.asid == 3
        assert new.satp_asid == new.s1_pte.asid == 9
        for scenario in (old, new):
            assert scenario.pmp_entries[0].addr == (scenario.pa & ~0x3FFF)
            assert scenario.pma_entries[0].addr == (scenario.pa & ~0x3FFF)
            assert scenario.pa + len(scenario.payload) <= scenario.pma_entries[0].addr + 0x4000
        assert env.random_scenario_records[0]["parameters"]["new_va"] == new.va
        entries.add(old.va)
    assert len(entries) > 1


def test_same_vpn_context_pair_tracks_pte_signature(monkeypatch) -> None:
    entries = set()
    for seed in range(1, 9):
        monkeypatch.setenv("TB_SEED", str(seed))
        old, new = same_vpn_context_scenarios(SimpleNamespace())
        assert (old, new) == same_vpn_context_scenarios(SimpleNamespace())
        assert (old.va, old.pa, old.payload) == (new.va, new.pa, new.payload)
        assert old.va & 0x3FFF == 0xF00
        assert old.s1_pte.pbmt == 0 and new.s1_pte.pbmt == 1
        assert old.satp_asid == old.s1_pte.asid == 3
        assert new.satp_asid == new.s1_pte.asid == 9
        assert old.pmp_entries == new.pmp_entries
        assert old.pma_entries == new.pma_entries
        entries.add(old.va)
    assert len(entries) > 1


def test_sfence_stage_entry_tracks_translation_and_permissions(monkeypatch) -> None:
    for s2xlate in range(4):
        entries = set()
        for seed in range(1, 9):
            monkeypatch.setenv("TB_SEED", str(seed))
            env = SimpleNamespace()
            scenario = _sfence_stage_scenario(env, f"sfence-stage-{s2xlate}", s2xlate=s2xlate)
            assert scenario == _sfence_stage_scenario(
                SimpleNamespace(), f"sfence-stage-{s2xlate}", s2xlate=s2xlate
            )
            assert scenario.va & 0x3FFF == 0xF00
            assert scenario.pa - scenario.va == 0x20_0000
            assert scenario.gpa == (scenario.va + 0x40_0000 if s2xlate in (2, 3) else None)
            assert scenario.page_count == 2
            assert scenario.payload[0:4] == b"\x13\x00\x00\x00"
            assert scenario.va % 0x1000 + len(scenario.payload) > 0x1000
            for permission in (*scenario.pmp_entries, *scenario.pma_entries):
                assert permission.addr == scenario.pa & ~0x3FFF
                assert scenario.pa + len(scenario.payload) <= permission.addr + permission.size
            assert env.random_scenario_records[0]["parameters"]["va"] == scenario.va
            assert env.random_scenario_records[0]["parameters"]["gpa"] == scenario.gpa
            entries.add(scenario.va)
        assert len(entries) > 1


@pytest.mark.parametrize("original,expected_fault", _relocation_cases(_TIMING_CASES))
def test_ptw_timing_entry_relocates_mapping_and_sector_lanes(monkeypatch, original, expected_fault) -> None:
    entries = set()
    for seed in range(1, 5):
        monkeypatch.setenv("TB_SEED", str(seed))
        env = SimpleNamespace()
        scenario = _randomize_ptw_timing(env, original, expected_fault)
        assert scenario == _randomize_ptw_timing(SimpleNamespace(), original, expected_fault)
        assert scenario.va & 0x3FFF == 0xF00
        assert scenario.pa - scenario.va == 0x20_0000
        assert scenario.gpa == (original.gpa + scenario.va - original.va if original.gpa is not None else None)
        assert scenario.payload == original.payload
        assert scenario.page_count == original.page_count
        pa_delta = scenario.pa - original.pa
        assert scenario.pmp_entries == tuple(replace(item, addr=item.addr + pa_delta)
                                             for item in original.pmp_entries)
        assert scenario.pma_entries == tuple(replace(item, addr=item.addr + pa_delta)
                                             for item in original.pma_entries)
        assert scenario.s1_sector_lanes == tuple(replace(lane, ppn=lane.ppn + (pa_delta >> 12))
                                                 for lane in original.s1_sector_lanes)
        assert env.random_scenario_records[0]["parameters"]["va"] == scenario.va
        entries.add(scenario.va)
    assert len(entries) > 1


@pytest.mark.parametrize("original,expected_paths", _relocation_cases(_NORMAL_CASES))
def test_normal_entry_preserves_page_offset_permissions_and_lanes(monkeypatch, original, expected_paths) -> None:
    entries = set()
    for seed in range(1, 5):
        monkeypatch.setenv("TB_SEED", str(seed))
        env = SimpleNamespace()
        scenario = _randomize_normal_ptw_timing(env, original, expected_paths)
        assert scenario == _randomize_normal_ptw_timing(SimpleNamespace(), original, expected_paths)
        assert scenario.va - original.va == scenario.pa - original.pa
        assert (scenario.va - original.va) % 0x8000 == 0
        assert scenario.va % 0x8000 == original.va % 0x8000
        assert scenario.gpa == (original.gpa + scenario.va - original.va if original.gpa is not None else None)
        assert scenario.payload == original.payload
        assert scenario.page_count == original.page_count
        assert scenario.pa + len(scenario.payload) <= (scenario.pa & ~0x1F_FFFF) + 0x20_0000
        delta = scenario.pa - original.pa
        assert scenario.pmp_entries == tuple(replace(item, addr=item.addr + delta)
                                             for item in original.pmp_entries)
        assert scenario.pma_entries == tuple(replace(item, addr=item.addr + delta)
                                             for item in original.pma_entries)
        assert scenario.s1_sector_lanes == tuple(replace(lane, ppn=lane.ppn + (delta >> 12))
                                                 for lane in original.s1_sector_lanes)
        assert env.random_scenario_records[0]["parameters"]["va"] == scenario.va
        entries.add(scenario.va)
    assert len(entries) > 1


def test_normal_pc_placement_does_not_consume_ptw_timing_rng(monkeypatch) -> None:
    original, expected_paths = _NORMAL_CASES[-1].values
    monkeypatch.setenv("TB_SEED", "1")
    scenario_label = original.scenario_id
    _, _, rng = scenario_rng(scenario_label)
    expected = (rng.randint(1, 5), rng.randint(1, 2), rng.randint(1, 4))
    scenario = _randomize_normal_ptw_timing(SimpleNamespace(), original, expected_paths)
    assert (scenario.ptw_response_latency, scenario.ptw_req_ready_high_cycles,
            scenario.ptw_req_ready_low_cycles) == expected


@pytest.mark.parametrize("original,expected_fault", _PROVENANCE_CASES)
def test_gstage_provenance_entry_tracks_override_vpn(monkeypatch, original, expected_fault) -> None:
    entries = set()
    for seed in range(1, 9):
        monkeypatch.setenv("TB_SEED", str(seed))
        env = SimpleNamespace()
        scenario = randomize_gstage_entry(env, original)
        assert scenario == randomize_gstage_entry(SimpleNamespace(), original)
        delta = scenario.va - original.va
        assert delta == scenario.pa - original.pa
        assert delta % 0x4000 == 0
        assert scenario.gpa == original.gpa + delta
        assert scenario.payload == original.payload
        assert scenario.ptw_response_overrides == tuple(
            replace(item, vpn=item.vpn + (delta >> 12)) for item in original.ptw_response_overrides
        )
        assert scenario.ptw_response_overrides[0].vpn == scenario.va >> 12
        assert env.random_scenario_records[0]["parameters"]["va"] == scenario.va
        entries.add(scenario.va)
    assert len(entries) > 1


def test_permission_entry_preserves_pmp_pma_boundaries(monkeypatch) -> None:
    originals = [*(case.values[0] for case in _PERMISSION_CASES), *(case.values[0] for case in _PMP_LOCK_MODE_CASES)]
    for original in originals:
        entries = set()
        for seed in range(1, 5):
            monkeypatch.setenv("TB_SEED", str(seed))
            env = SimpleNamespace()
            scenario = randomize_permission_entry(env, original)
            assert scenario == randomize_permission_entry(SimpleNamespace(), original)
            delta = scenario.pa - original.pa
            assert scenario.va - original.va == delta
            assert delta % 0x4000 == 0
            assert scenario.va & 0x3FFF == original.va & 0x3FFF
            assert scenario.pa + len(scenario.payload) <= (scenario.pa & ~0x1F_FFFF) + 0x20_0000
            assert scenario.pmp_entries == tuple(replace(item, addr=item.addr + delta) for item in original.pmp_entries)
            assert scenario.pma_entries == tuple(replace(item, addr=item.addr + delta) for item in original.pma_entries)
            assert scenario.payload == original.payload
            assert env.random_scenario_records[0]["parameters"]["pa"] == scenario.pa
            entries.add(scenario.va)
        assert len(entries) > 1
