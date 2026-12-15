"""Check fence sideband inputs and sequential redirects on the Frontend DUT."""

import os

import pytest

from env.model.golden_trace import GoldenTrace, TraceEntry


pytestmark = pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1",
    reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration",
)


@pytest.mark.parametrize("mode", ["auto_python", "auto_bin", "manual_python"])
def test_backend_fence_redirects_to_next_pc(env, mode) -> None:
    base = 0x80001000
    fence_i, sfence_vma, fence = 0x0000100F, 0x12000073, 0x0FF0000F
    fences = {
        4: (fence_i, "fencei"),
        5: (fence_i, "fencei"),
        6: (fence, None),
        15: (sfence_vma, "sfence"),
        16: (sfence_vma, "sfence"),
        17: (fence_i, "fencei"),
    }
    instructions = [0x00000013] * 4096
    for index, (instruction, _) in fences.items():
        instructions[index] = instruction
    expected = {base + 4 * index: (*item, base + 4 * (index + 1)) for index, item in fences.items()}
    if mode == "auto_bin":
        # A cold forward branch exposes a wrong-path FENCE.I before the
        # golden replay redirects to the first correct-path fence.
        instructions[0] = 0x00000863  # BEQ x0,x0,+16
        instructions[1] = fence_i
        branch_target = min(expected)
        expected = {base: (instructions[0], None, branch_target), **expected}
    env.load_program(b"".join(word.to_bytes(4, "little") for word in instructions), base)
    if mode == "auto_bin":
        trace = [TraceEntry(0, base, instructions[0], 4, "branch", True, branch_target)]
        trace.extend(
            TraceEntry(index - 3, base + 4 * index, instructions[index], 4)
            for index in range(4, len(instructions))
        )
        env.backend_model.set_golden_trace(GoldenTrace(trace))
    env.backend_model.set_backend_mode(mode)
    env.initialize(reset_vector=base, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(base)

    ftq = env.backend_to_ftq_if
    pulses = []
    sources = {}
    redirects = []
    commits = []
    seen = 0
    expected_order = list(expected)
    for _ in range(4000):
        env.step(1)
        cycle = env.current_cycle
        snapshot = env.monitor.cycle_snapshot.cfvec
        observations = env.monitor.observations
        for obs in observations[seen:]:
            if obs.pc in expected:
                assert obs.instr == expected[obs.pc][0] and not obs.is_rvc
                assert obs.cycle == snapshot.cycle
                slot = snapshot.slots[obs.slot]
                sources[obs.pc] = (slot.ftq_flag, slot.ftq_value, slot.ftq_offset)
        seen = len(observations)
        if env.clock_reset.io_fencei.value:
            pulses.append((cycle, "fencei"))
        if env.ptw_if.sfence_valid.value:
            pulses.append((cycle, "sfence"))
            assert env.ptw_if.sfence_bits_rs1.value == env.ptw_if.sfence_bits_rs2.value == 1
            assert env.ptw_if.sfence_bits_addr.value == env.ptw_if.sfence_bits_id.value == 0
            assert env.ptw_if.sfence_bits_hv.value == env.ptw_if.sfence_bits_hg.value == 0
        if ftq.commit_valid.value:
            commits.append((cycle, (ftq.commit_bits_flag.value, ftq.commit_bits_value.value)))
        if ftq.redirect_valid.value:
            pc = ftq.redirect_bits_pc.value
            assert len(redirects) < len(expected_order) and pc == expected_order[len(redirects)], (hex(pc), redirects)
            assert pc in sources, (hex(pc), sources)
            assert ftq.redirect_bits_target.value == expected[pc][2]
            assert ftq.redirect_bits_level.value == 0
            assert ftq.redirect_bits_satp_flush.value == 0
            identity = (ftq.redirect_bits_ftq_idx_flag.value, ftq.redirect_bits_ftq_idx_value.value)
            assert (*identity, ftq.redirect_bits_ftq_offset.value) == sources[pc]
            redirects.append((cycle, pc, identity))
        if len(redirects) == len(expected_order) and cycle >= redirects[-1][0] + 48:
            break

    assert len(redirects) == len(expected_order), redirects
    if mode == "auto_bin":
        assert any(
            obs.pc == base + 4 and obs.instr == fence_i and obs.cycle < redirects[0][0]
            for obs in env.monitor.observations
        )
    pulse_redirects = [(cycle, expected[pc][1]) for cycle, pc, _ in redirects if expected[pc][1]]
    assert len(pulses) == len(pulse_redirects), (pulses, redirects)
    for (pulse_cycle, pulse), (redirect_cycle, expected_pulse) in zip(pulses, pulse_redirects):
        assert pulse == expected_pulse and 1 <= redirect_cycle - pulse_cycle <= 3

    for redirect_number, (cycle, pc, ftq_id) in enumerate(redirects):
        source_commits = [commit_cycle for commit_cycle, identity in commits if identity == ftq_id]
        assert len(source_commits) == 1 and source_commits[0] > cycle, (hex(pc), cycle, source_commits)
        next_redirect = (
            redirects[redirect_number + 1][0] if redirect_number + 1 < len(redirects) else env.current_cycle + 1
        )
        recovered = [obs.pc for obs in env.monitor.observations if cycle + 2 < obs.cycle < next_redirect]
        target = expected[pc][2]
        recovery_count = 16 if redirect_number == len(redirects) - 1 else 1
        assert recovered[:recovery_count] == list(range(target, target + 4 * recovery_count, 4)), (
            hex(pc), recovered[:16]
        )
    assert env.backend_model._current_recovery_target_pc() is None
    assert not env.monitor.get_errors()
    assert not env.get_errors()
