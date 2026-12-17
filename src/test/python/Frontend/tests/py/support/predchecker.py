"""Shared PredChecker stimulus for directed Frontend tests."""

from __future__ import annotations

from env.core.transactions import ProgramImage
from env.sequences import LoadProgramSequence
from env.support.signal_utils import read_first_signal
from tests.py.support.instructions import encode_c_j as _c_j, encode_jal_x0 as _jal_x0


_BASE = 0x80000000
_BLOCK_BYTES = 64
_BLOCK_COUNT = 8
_CNOP = 0x0001
_ADDI_X0_X0_0 = 0x00000013
_BRANCH_SAME_TARGET = 0x02000163
_IFU_PREFIX = "Frontend_top.Frontend.inner_ifu.__Vtogcov__"
_OBSERVABLE_S2_SLOTS = 35


def _trained_block_end_loop(
    branch_halfword: int = 15,
    *,
    rvi_jal: bool = False,
) -> bytes:
    assert 0 <= int(branch_halfword) < 16
    if rvi_jal:
        assert int(branch_halfword) < 15
    halfwords: list[int] = []
    for block in range(_BLOCK_COUNT):
        current = [_CNOP] * 32
        branch_pc = block * _BLOCK_BYTES + int(branch_halfword) * 2
        target = (block + 1) * _BLOCK_BYTES if block + 1 < _BLOCK_COUNT else 0
        if rvi_jal:
            encoded = _jal_x0(target - branch_pc)
            current[int(branch_halfword)] = encoded & 0xFFFF
            current[int(branch_halfword) + 1] = encoded >> 16
        else:
            current[int(branch_halfword)] = _c_j(target - branch_pc)
        halfwords.extend(current)
    return b"".join(value.to_bytes(2, "little") for value in halfwords)


def _load_and_reset(
    env,
    *,
    branch_halfword: int = 15,
    rvi_jal: bool = False,
    base: int = _BASE,
) -> None:
    LoadProgramSequence(
        image=ProgramImage(
            payload=_trained_block_end_loop(
                branch_halfword,
                rvi_jal=rvi_jal,
            ),
            base_addr=base,
        ),
        step_cycles=0,
    ).run(env)
    env.initialize(reset_vector=base, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(base)


def _read_direct(env, *names: str) -> int | None:
    return read_first_signal(env.dut, names)


def _pulse_fencei(
    env,
    *,
    target_pc: int,
    transaction_id: str | None = None,
    delay_cycles: int = 0,
    timeout_cycles: int = 64,
):
    """Issue one complete fence.i plus backend redirect transaction."""
    transaction = env.issue_fence_i(
        transaction_id=transaction_id,
        target_pc=int(target_pc),
        delay_cycles=int(delay_cycles),
        timeout_cycles=int(timeout_cycles),
    )
    return env.wait_fence_i(transaction, max_cycles=max(32, int(timeout_cycles) + 8))


def run_until_redirect(env, *, max_cycles: int = 4000) -> None:
    """Run the stimulus window, ending early on a checker redirect."""
    for _ in range(max_cycles):
        env.step(1)
        if _read_direct(
            env,
            "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_valid",
            "Frontend_top.Frontend.inner_ifu.predChecker.__Vtogcov__io_resp_stage2Out_checkerRedirect_valid",
        ) == 1:
            break
