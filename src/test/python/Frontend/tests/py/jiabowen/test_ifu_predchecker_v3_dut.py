from __future__ import annotations

import os

import pytest

from env.core.transactions import ProgramImage
from env.funcov.py.ifu.owner_v3_funcov import OWNER_V3_EVENT_TYPE
from env.funcov.py.ifu.cacheable_pipeline_funcov import _native_signal_names
from env.sequences import LoadProgramSequence
from env.support.pc_utils import fold_pc


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_BASE = 0x80000000
_BLOCK_BYTES = 64
_BLOCK_COUNT = 8
_CNOP = 0x0001
_ADDI_X0_X0_0 = 0x00000013
_BRANCH_SAME_TARGET = 0x02000163
_C_JALR_X1 = 0x9082
_JALR_X0_X0_0 = 0x00000067
_CROSS_TRAIN_LOOP_OFFSET = 0x3E
_CROSS_TRAIN_RVI_OFFSET = 0x5E
_CROSS_TRAIN_SECOND_START_OFFSET = 0x60
_CROSS_TRAIN_BRANCH_OFFSET = 0x74
_CROSS_TRAIN_LONG_BLOCK_OFFSET = 0x100
_CROSS_TRAIN_LONG_BRANCH_OFFSET = 0x13E
_CROSS_TRAIN_ADDI_S1 = 0x00148493
_IFU_PREFIX = "Frontend_top.Frontend.inner_ifu."
_OBSERVABLE_S2_SLOTS = 35
_PREDICTOR_WARMUP_OWNER_BINS = (
    "BIN-899",
    "BIN-919",
    "BIN-930",
    "BIN-938",
    "BIN-939",
    "BIN-941",
    "BIN-945",
    "BIN-946",
    "BIN-966",
    "BIN-967",
    "BIN-969",
)


def _c_j(offset: int) -> int:
    assert int(offset) % 2 == 0
    assert -(1 << 11) <= int(offset) < (1 << 11)
    imm = int(offset) & 0xFFF
    return (
        (0b101 << 13)
        | (((imm >> 11) & 0x1) << 12)
        | (((imm >> 4) & 0x1) << 11)
        | (((imm >> 8) & 0x3) << 9)
        | (((imm >> 10) & 0x1) << 8)
        | (((imm >> 6) & 0x1) << 7)
        | (((imm >> 7) & 0x1) << 6)
        | (((imm >> 1) & 0x7) << 3)
        | (((imm >> 5) & 0x1) << 2)
        | 0b01
    )


def _jal_x0(offset: int) -> int:
    assert int(offset) % 2 == 0
    assert -(1 << 20) <= int(offset) < (1 << 20)
    imm = int(offset) & 0x1FFFFF
    return (
        (((imm >> 20) & 0x1) << 31)
        | (((imm >> 1) & 0x3FF) << 21)
        | (((imm >> 11) & 0x1) << 20)
        | (((imm >> 12) & 0xFF) << 12)
        | 0x6F
    )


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
) -> None:
    LoadProgramSequence(
        image=ProgramImage(
            payload=_trained_block_end_loop(
                branch_halfword,
                rvi_jal=rvi_jal,
            ),
            base_addr=_BASE,
        ),
        step_cycles=0,
    ).run(env)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(_BASE)


def _cross_block_not_taken_training_loop(*, stitch_rvi: bool = False) -> bytes:
    halfwords: list[int] = [_CNOP] * (_CROSS_TRAIN_LOOP_OFFSET // 2)
    halfwords.extend([_CNOP] * 17)
    assert len(halfwords) * 2 == _CROSS_TRAIN_SECOND_START_OFFSET
    halfwords.extend([_CNOP] * 10)
    assert len(halfwords) * 2 == _CROSS_TRAIN_BRANCH_OFFSET
    halfwords.append(
        _c_j(_CROSS_TRAIN_LONG_BLOCK_OFFSET - _CROSS_TRAIN_BRANCH_OFFSET)
    )
    halfwords.extend(
        [_CNOP] * ((_CROSS_TRAIN_LONG_BLOCK_OFFSET - len(halfwords) * 2) // 2)
    )
    halfwords.extend([_CNOP] * 31)
    assert len(halfwords) * 2 == _CROSS_TRAIN_LONG_BRANCH_OFFSET
    halfwords.append(
        _c_j(_CROSS_TRAIN_LOOP_OFFSET - _CROSS_TRAIN_LONG_BRANCH_OFFSET)
    )
    halfwords.extend([_CNOP] * 64)
    if stitch_rvi:
        index = _CROSS_TRAIN_RVI_OFFSET // 2
        halfwords[index : index + 2] = [
            _CROSS_TRAIN_ADDI_S1 & 0xFFFF,
            _CROSS_TRAIN_ADDI_S1 >> 16,
        ]
    return b"".join(int(halfword).to_bytes(2, "little") for halfword in halfwords)


def _cross_block_second_start_taken_training_loop() -> bytes:
    """Train a taken CFI at block1 offset 0 across a 0x3e -> 0x60 boundary.

    Block0 at 0x3e is a 17-halfword fall-through ending at 0x60.  A C.J at
    0x60 trains BPU position 0 for the second block, while 0x5e remains a
    16-bit C.NOP.  Replacing 0x5e..0x61 with one 32-bit RVI turns it into a
    cross-block Non-CFI whose trained taken bit lands at position 15.
    """

    halfwords: list[int] = [_CNOP] * (_CROSS_TRAIN_SECOND_START_OFFSET // 2)
    assert len(halfwords) * 2 == _CROSS_TRAIN_SECOND_START_OFFSET
    halfwords.append(
        _c_j(_CROSS_TRAIN_LONG_BLOCK_OFFSET - _CROSS_TRAIN_SECOND_START_OFFSET)
    )
    halfwords.extend(
        [_CNOP] * ((_CROSS_TRAIN_LONG_BLOCK_OFFSET - len(halfwords) * 2) // 2)
    )
    assert len(halfwords) * 2 == _CROSS_TRAIN_LONG_BLOCK_OFFSET
    halfwords.append(
        _c_j(_CROSS_TRAIN_LOOP_OFFSET - _CROSS_TRAIN_LONG_BLOCK_OFFSET)
    )
    halfwords.extend([_CNOP] * 64)
    return b"".join(int(halfword).to_bytes(2, "little") for halfword in halfwords)


def _load_cross_block_not_taken_training_and_reset(env, *, stitch_rvi: bool = False) -> int:
    payload = _cross_block_not_taken_training_loop(stitch_rvi=stitch_rvi)
    LoadProgramSequence(
        image=ProgramImage(payload=payload, base_addr=_BASE),
        step_cycles=0,
    ).run(env)
    env.icache_agent.configure(
        hit_latency=1,
        miss_latency=8,
        miss_rate=0.0,
        seed=0x976,
    )
    loop_start = _BASE + _CROSS_TRAIN_LOOP_OFFSET
    env.initialize(reset_vector=loop_start, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(loop_start)
    return _BASE + _CROSS_TRAIN_RVI_OFFSET


def _load_cross_block_second_start_taken_training_and_reset(env) -> int:
    payload = _cross_block_second_start_taken_training_loop()
    LoadProgramSequence(
        image=ProgramImage(payload=payload, base_addr=_BASE),
        step_cycles=0,
    ).run(env)
    env.icache_agent.configure(
        hit_latency=1,
        miss_latency=8,
        miss_rate=0.0,
        seed=0x985,
    )
    loop_start = _BASE + _CROSS_TRAIN_LOOP_OFFSET
    env.initialize(reset_vector=loop_start, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(loop_start)
    return _BASE + _CROSS_TRAIN_RVI_OFFSET


def _read_required(recorder, *names: str) -> int:
    value = recorder._read_first_dut_signal(
        recorder.env.dut,
        _native_signal_names(names),
    )
    assert value is not None, f"required V3 PredChecker signal is unavailable: {names}"
    return int(value)


def _read_optional(recorder, *names: str) -> int | None:
    value = recorder._read_first_dut_signal(
        recorder.env.dut,
        _native_signal_names(names),
    )
    return None if value is None else int(value)


def _read_direct(env, *names: str) -> int | None:
    for name in _native_signal_names(names):
        try:
            signal = getattr(env.dut, str(name), None)
            if signal is None:
                getter = getattr(env.dut, "GetInternalSignal", None)
                signal = getter(str(name)) if callable(getter) else None
            value = None if signal is None else getattr(signal, "value", None)
            if value is not None:
                return int(value)
        except Exception:
            continue
    return None


def _s2_has_predicted_taken_at(recorder, target_pc: int) -> bool:
    for slot in range(_OBSERVABLE_S2_SLOTS):
        prefix = f"{_IFU_PREFIX}s2_alignedInstrVec_{slot}_"
        if _read_required(recorder, prefix + "valid") != 1:
            continue
        pc = _read_required(
            recorder,
            f"{_IFU_PREFIX}s2_alignedInstrPcVec_{slot}_addr",
            f"Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_{slot}_addr",
        ) << 1
        if pc == int(target_pc) and _read_required(recorder, prefix + "isPredTaken") == 1:
            return True
    return False


def _s2_has_cross_training_window(recorder) -> bool:
    if (
        _read_required(recorder, _IFU_PREFIX + "s2_valid_valid") != 1
        or _read_required(recorder, _IFU_PREFIX + "s2_flush") != 0
    ):
        return False
    block_prefixes = tuple(f"{_IFU_PREFIX}s2_fetchBlock_{index}_" for index in range(2))
    if any(_read_required(recorder, prefix + "valid") != 1 for prefix in block_prefixes):
        return False
    starts = tuple(
        _read_required(
            recorder,
            prefix + "startVAddr_addr",
            prefix.replace(".__Vtogcov__", ".") + "startVAddr_addr",
        )
        << 1
        for prefix in block_prefixes
    )
    sizes = tuple(_read_required(recorder, prefix + "size") for prefix in block_prefixes)
    taken_valid = tuple(
        _read_required(recorder, prefix + "takenCfiOffset_valid")
        for prefix in block_prefixes
    )
    taken_bits = tuple(
        _read_required(recorder, prefix + "takenCfiOffset_bits")
        for prefix in block_prefixes
    )
    ftq = tuple(
        (
            _read_required(recorder, prefix + "ftqIdx_flag"),
            _read_required(recorder, prefix + "ftqIdx_value"),
        )
        for prefix in block_prefixes
    )
    return (
        starts
        == (
            _BASE + _CROSS_TRAIN_LOOP_OFFSET,
            _BASE + _CROSS_TRAIN_SECOND_START_OFFSET,
        )
        and sizes == (17, 11)
        and taken_valid == (0, 1)
        and taken_bits == (16, 10)
        and ftq[0] != ftq[1]
    )


def _warm_until_prediction(env, branch_pc: int, max_cycles: int = 6000) -> None:
    recorder = env.functional_coverage
    assert recorder is not None
    for _ in range(int(max_cycles)):
        env.step(1)
        if _s2_has_predicted_taken_at(recorder, branch_pc):
            return
    raise AssertionError(
        {
            "reason": "block-end C.J did not become a taken V3 prediction",
            "branch_pc": hex(int(branch_pc)),
            "cycles": int(max_cycles),
            "backend": env.backend_model.get_stats(),
            "icache": env.icache_agent.get_stats(),
        }
    )


def _warm_until_cross_training_window(env, max_cycles: int = 4000) -> None:
    recorder = env.functional_coverage
    assert recorder is not None
    for _ in range(int(max_cycles)):
        env.step(1)
        if _s2_has_cross_training_window(recorder):
            return
    raise AssertionError(
        {
            "reason": "17+11 fixture did not reach its explicit two-fetch window",
            "cycles": int(max_cycles),
            "backend": env.backend_model.get_stats(),
            "icache": env.icache_agent.get_stats(),
        }
    )


def _s2_fetch_block_values(recorder, index: int) -> dict:
    prefix = f"{_IFU_PREFIX}s2_fetchBlock_{index}_"
    start_addr = _read_required(
        recorder,
        prefix + "startVAddr_addr",
        prefix.replace(".__Vtogcov__", ".") + "startVAddr_addr",
    )
    return {
        "valid": _read_required(recorder, prefix + "valid"),
        "start": int(start_addr) << 1,
        "size": _read_required(recorder, prefix + "size"),
        "taken_valid": _read_required(recorder, prefix + "takenCfiOffset_valid"),
        "taken_bits": _read_required(recorder, prefix + "takenCfiOffset_bits"),
        "ftq": (
            _read_required(recorder, prefix + "ftqIdx_flag"),
            _read_required(recorder, prefix + "ftqIdx_value"),
        ),
    }


def _s2_has_second_start_taken_training_prediction(recorder) -> bool:
    """Observe BPU's trained 0x60@0 prediction before modifying 0x5e.

    In the short 0x3e->0x60->0x100 loop the PNR gate can keep block1.valid=0
    even after BPU trained 0x60 taken at offset 0.  This helper is only the
    pre-patch training precondition; the actual owner witness must still be a
    valid two-block S2 request with isCrossBlockInstr=1.
    """

    if (
        _read_required(recorder, _IFU_PREFIX + "s2_valid_valid") != 1
        or _read_required(recorder, _IFU_PREFIX + "s2_flush") != 0
    ):
        return False
    block0 = _s2_fetch_block_values(recorder, 0)
    block1 = _s2_fetch_block_values(recorder, 1)
    return (
        block0["valid"] == 1
        and block0["start"] == _BASE + _CROSS_TRAIN_LOOP_OFFSET
        and block0["size"] == 17
        and block0["taken_valid"] == 0
        and block0["taken_bits"] == 16
        and block1["start"] == _BASE + _CROSS_TRAIN_SECOND_START_OFFSET
        and block1["size"] == 1
        and block1["taken_valid"] == 1
        and block1["taken_bits"] == 0
        and block0["ftq"] != block1["ftq"]
    )


def _s2_has_return_taken_training_prediction(recorder) -> bool:
    if (
        _read_required(recorder, _IFU_PREFIX + "s2_valid_valid") != 1
        or _read_required(recorder, _IFU_PREFIX + "s2_flush") != 0
    ):
        return False
    block0 = _s2_fetch_block_values(recorder, 0)
    return (
        block0["valid"] == 1
        and block0["start"] == _BASE + _CROSS_TRAIN_LONG_BLOCK_OFFSET
        and block0["size"] == 1
        and block0["taken_valid"] == 1
        and block0["taken_bits"] == 0
    )


def _warm_until_second_start_taken_training_prediction(
    env, max_cycles: int = 4000
) -> None:
    recorder = env.functional_coverage
    assert recorder is not None
    saw_second_start = False
    saw_return = False
    for _ in range(int(max_cycles)):
        env.step(1)
        if _s2_has_second_start_taken_training_prediction(recorder):
            saw_second_start = True
        if _s2_has_return_taken_training_prediction(recorder):
            saw_return = True
        if saw_second_start and saw_return:
            return
    raise AssertionError(
        {
            "reason": "0x3e->0x60 training predictions did not stabilize",
            "saw_second_start_taken": saw_second_start,
            "saw_return_taken": saw_return,
            "cycles": int(max_cycles),
            "backend": env.backend_model.get_stats(),
            "icache": env.icache_agent.get_stats(),
        }
    )


def _warm_until_first_taken_two_fetch_window(
    env,
    *,
    max_cycles: int = 6000,
) -> tuple[int, int]:
    """Wait until a trained first-block CFI reaches a real two-fetch window."""

    recorder = env.functional_coverage
    assert recorder is not None
    for _ in range(int(max_cycles)):
        env.step(1)
        block0 = _IFU_PREFIX + "s2_fetchBlock_0_"
        block1 = _IFU_PREFIX + "s2_fetchBlock_1_"
        if (
            _read_required(recorder, block0 + "valid") != 1
            or _read_required(recorder, block1 + "valid") != 1
            or _read_required(recorder, block0 + "takenCfiOffset_valid") != 1
            or _read_required(recorder, block0 + "takenCfiOffset_bits") != 14
        ):
            continue
        starts = (
            _read_required(
                recorder,
                block0 + "startVAddr_addr",
                block0.replace(".__Vtogcov__", ".") + "startVAddr_addr",
            )
            << 1,
            _read_required(
                recorder,
                block1 + "startVAddr_addr",
                block1.replace(".__Vtogcov__", ".") + "startVAddr_addr",
            )
            << 1,
        )
        return tuple(int(value) for value in starts)
    raise AssertionError(
        {
            "reason": "trained first-block CFI did not reach a real two-fetch window",
            "cycles": int(max_cycles),
            "backend": env.backend_model.get_stats(),
            "icache": env.icache_agent.get_stats(),
        }
    )


def _pulse_fencei(
    env,
    *,
    target_pc: int,
    transaction_id: str | None = None,
    redirect_delay_cycles: int = 1,
    timeout_cycles: int = 64,
):
    transaction = env.issue_fence_i(
        transaction_id=transaction_id,
        target_pc=int(target_pc),
        delay_cycles=0,
        redirect_delay_cycles=int(redirect_delay_cycles),
        timeout_cycles=int(timeout_cycles),
    )
    return env.wait_fence_i(transaction, max_cycles=max(32, int(timeout_cycles) + 8))


def _replace_u32s_while_fencei_held(
    env,
    replacements: tuple[tuple[int, int], ...],
    *,
    redirect_target: int,
    transaction_id: str | None = None,
) -> None:
    env.backend_model.set_can_accept(0)
    assert not env.monitor.get_errors()
    transaction = env.issue_fence_i(
        transaction_id=transaction_id,
        target_pc=int(redirect_target),
        delay_cycles=0,
        redirect_delay_cycles=2,
        timeout_cycles=64,
    )
    env.wait_fence_i_drive(transaction, max_cycles=64)
    # Let the top-level pulse pass through Frontend's registered ICache input
    # before replacing the backing memory.
    env.step(2)
    for address, value in replacements:
        env.memory.write_u32(int(address), int(value))
    env.wait_fence_i(transaction, max_cycles=72)
    env.step(2)
    env.backend_model.set_can_accept(1)


def _replace_u32_while_fencei_held(
    env,
    address: int,
    value: int,
    *,
    redirect_target: int,
    transaction_id: str | None = None,
) -> None:
    _replace_u32s_while_fencei_held(
        env,
        ((int(address), int(value)),),
        redirect_target=redirect_target,
        transaction_id=transaction_id,
    )


def _replace_u32s_after_redirect_flush(
    env,
    replacements: tuple[tuple[int, int], ...],
    *,
    redirect_target: int,
    reason: str,
) -> None:
    """Retarget a trained window without exposing an old accepted payload."""
    env.backend_model.set_can_accept(0)
    env.step(2)
    assert not env.monitor.get_errors()
    transaction = env.issue_fence_i(
        transaction_id=str(reason),
        target_pc=int(redirect_target),
        delay_cycles=0,
        redirect_delay_cycles=2,
        timeout_cycles=64,
    )
    env.wait_fence_i(transaction, max_cycles=72)
    for address, value in replacements:
        env.memory.write_u32(int(address), int(value))
    env.step(2)
    env.backend_model.set_can_accept(1)


def _replace_u32_after_redirect_flush(
    env,
    address: int,
    value: int,
    *,
    redirect_target: int,
    reason: str,
) -> None:
    _replace_u32s_after_redirect_flush(
        env,
        ((int(address), int(value)),),
        redirect_target=redirect_target,
        reason=reason,
    )


def _replace_u16_after_redirect_flush(
    env,
    address: int,
    value: int,
    *,
    redirect_target: int,
    reason: str,
) -> None:
    """RVC variant of the redirect/fence.i replacement helper."""
    env.backend_model.set_can_accept(0)
    env.step(2)
    assert not env.monitor.get_errors()
    transaction = env.issue_fence_i(
        transaction_id=str(reason),
        target_pc=int(redirect_target),
        delay_cycles=0,
        redirect_delay_cycles=2,
        timeout_cycles=64,
    )
    env.wait_fence_i(transaction, max_cycles=72)
    env.memory.write_u16(int(address), int(value))
    env.step(2)
    env.backend_model.set_can_accept(1)


def test_cross_block_not_taken_training_layout_is_contiguous() -> None:
    payload = _cross_block_not_taken_training_loop()
    assert payload[
        _CROSS_TRAIN_RVI_OFFSET : _CROSS_TRAIN_SECOND_START_OFFSET + 2
    ] == (_CNOP.to_bytes(2, "little") * 2)
    assert int.from_bytes(
        payload[_CROSS_TRAIN_BRANCH_OFFSET : _CROSS_TRAIN_BRANCH_OFFSET + 2],
        "little",
    ) == _c_j(
        _CROSS_TRAIN_LONG_BLOCK_OFFSET - _CROSS_TRAIN_BRANCH_OFFSET
    )
    assert int.from_bytes(
        payload[
            _CROSS_TRAIN_LONG_BRANCH_OFFSET : _CROSS_TRAIN_LONG_BRANCH_OFFSET + 2
        ],
        "little",
    ) == _c_j(
        _CROSS_TRAIN_LOOP_OFFSET - _CROSS_TRAIN_LONG_BRANCH_OFFSET
    )

    stitched = _cross_block_not_taken_training_loop(stitch_rvi=True)
    end = _CROSS_TRAIN_RVI_OFFSET + 4
    assert _CROSS_TRAIN_RVI_OFFSET + 2 == _CROSS_TRAIN_SECOND_START_OFFSET
    assert len(stitched) == len(payload)
    assert stitched[:_CROSS_TRAIN_RVI_OFFSET] == payload[:_CROSS_TRAIN_RVI_OFFSET]
    assert stitched[_CROSS_TRAIN_RVI_OFFSET:end] == _CROSS_TRAIN_ADDI_S1.to_bytes(4, "little")
    assert stitched[end:] == payload[end:]


def test_cross_block_second_start_taken_training_layout_is_contiguous() -> None:
    payload = _cross_block_second_start_taken_training_loop()
    assert len(payload) > _CROSS_TRAIN_LONG_BLOCK_OFFSET + 64
    assert payload[_CROSS_TRAIN_RVI_OFFSET:_CROSS_TRAIN_SECOND_START_OFFSET] == (
        _CNOP.to_bytes(2, "little")
    )
    assert int.from_bytes(
        payload[_CROSS_TRAIN_SECOND_START_OFFSET : _CROSS_TRAIN_SECOND_START_OFFSET + 2],
        "little",
    ) == _c_j(
        _CROSS_TRAIN_LONG_BLOCK_OFFSET - _CROSS_TRAIN_SECOND_START_OFFSET
    )
    assert int.from_bytes(
        payload[
            _CROSS_TRAIN_LONG_BLOCK_OFFSET : _CROSS_TRAIN_LONG_BLOCK_OFFSET + 2
        ],
        "little",
    ) == _c_j(
        _CROSS_TRAIN_LOOP_OFFSET - _CROSS_TRAIN_LONG_BLOCK_OFFSET
    )

    patched = bytearray(payload)
    patched[_CROSS_TRAIN_RVI_OFFSET : _CROSS_TRAIN_RVI_OFFSET + 4] = (
        _ADDI_X0_X0_0.to_bytes(4, "little")
    )
    assert int.from_bytes(
        patched[_CROSS_TRAIN_RVI_OFFSET : _CROSS_TRAIN_RVI_OFFSET + 4],
        "little",
    ) == _ADDI_X0_X0_0
    assert patched[_CROSS_TRAIN_SECOND_START_OFFSET : _CROSS_TRAIN_SECOND_START_OFFSET + 2] == b"\0\0"
    assert ((_BASE + _CROSS_TRAIN_RVI_OFFSET) >> 1) & 0xF == 15
    assert (_ADDI_X0_X0_0 & 0x7F) == 0x13
    static_jal = _jal_x0(_CROSS_TRAIN_LONG_BLOCK_OFFSET - _CROSS_TRAIN_RVI_OFFSET)
    assert (static_jal & 0x7F) == 0x6F
    assert (_JALR_X0_X0_0 & 0x7F) == 0x67
    assert ((_JALR_X0_X0_0 >> 15) & 0x1F) == 0


@pytest.mark.funcov_bins("BIN-849")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_cross_block_rvi_preserves_raw_selector(env) -> None:
    """A fall-through RVI starts in block 0 and enqueues with block 1's FTQ pointer."""
    rvi_pc = _load_cross_block_not_taken_training_and_reset(env, stitch_rvi=True)
    recorder = env.functional_coverage
    assert recorder is not None

    def read(stem: str) -> int:
        return _read_required(recorder, _IFU_PREFIX + stem)

    saw_dual_window = False
    for _ in range(2048):
        env.step(1)
        if not _s2_has_cross_training_window(recorder):
            continue
        if read("s2_valid_valid") != 1 or read("s2_flush") != 0:
            continue
        saw_dual_window = True
        if read("io_toIBuffer_valid") != 1 or read("io_toIBuffer_ready") != 1:
            continue
        assert read("s2_useUncacheFetch") == 0
        valid = read("io_toIBuffer_bits_valid")
        enabled = read("io_toIBuffer_bits_enqEnable")
        # Sixteen C.NOPs precede the RVI, and IFU alignment shifts by 0–3 slots.
        for lane in range(16, 20):
            if not ((valid & enabled) >> lane) & 1:
                continue
            if read(f"s2_alignedInstrPcVec_{lane}_addr") << 1 != rvi_pc:
                continue
            prefix = f"s2_alignedInstrVec_{lane}_"
            assert read(prefix + "blockSel") == 0
            assert read(prefix + "isCrossBlockInstr") == 1
            assert read(prefix + "isRvc") == read(prefix + "endOffset") == 0
            assert read(prefix + "data") == _CROSS_TRAIN_ADDI_S1
            predecode = f"s2_alignedPdInfoVec_{lane}_"
            assert read(predecode + "isRVC") == 0
            assert read(predecode + "brAttribute_branchType") == 0
            assert read(predecode + "brAttribute_rasAction") == 0
            assert read(f"io_toIBuffer_bits_instrs_{lane}") == _CROSS_TRAIN_ADDI_S1
            assert read(f"io_toIBuffer_bits_isRvc_{lane}") == 0
            assert read(f"io_toIBuffer_bits_foldpc_{lane}") == fold_pc(rvi_pc)
            assert read(f"io_toIBuffer_bits_instrEndOffset_{lane}_offset") == 0
            first_tag, second_tag = (
                (read(f"s2_fetchBlock_{block}_ftqIdx_flag"), read(f"s2_fetchBlock_{block}_ftqIdx_value"))
                for block in range(2)
            )
            assert first_tag != second_tag
            output_tag = (
                read(f"io_toIBuffer_bits_ftqPtr_{lane}_flag"),
                read(f"io_toIBuffer_bits_ftqPtr_{lane}_value"),
            )
            assert output_tag == second_tag
            env.step(1)
            assert not env.monitor.get_errors()
            assert not env.get_errors()
            return
    pytest.fail(f"cross-block RVI did not enqueue (saw live dual window={saw_dual_window})")


def _run_until_bin(
    env,
    group: str,
    name: str,
    max_cycles: int = 4000,
    debug_pc: int | None = None,
) -> None:
    recorder = env.functional_coverage
    debug_events: list[dict] = []
    for _ in range(int(max_cycles)):
        env.step(1)
        if recorder is not None and recorder.key_hit(group, name):
            return
        if recorder is None and group == "ifu_predchecker_v3_fault":
            redirect_valid = _read_direct(
                env,
                "Frontend_top.Frontend.inner_ifu.predChecker.__Vtogcov__io_resp_stage2Out_checkerRedirect_valid",
                "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_valid",
            )
            invalid_taken = _read_direct(
                env,
                "Frontend_top.Frontend.inner_ifu.predChecker.__Vtogcov__io_resp_stage2Out_checkerRedirect_bits_invalidTaken",
                "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_invalidTaken",
            )
            not_cfi_taken = _read_direct(
                env,
                "Frontend_top.Frontend.inner_ifu.predChecker.__Vtogcov__io_resp_stage2Out_checkerRedirect_bits_notCfiTaken",
                "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_notCfiTaken",
            )
            if name == "invalid_taken" and redirect_valid == 1 and invalid_taken == 1:
                return
            if name == "not_cfi_taken" and redirect_valid == 1 and not_cfi_taken == 1:
                return
        if debug_pc is None or recorder is None:
            continue
        s1 = {
            "cycle": int(env.current_cycle),
            "stage": "s1",
            "valid": _read_optional(recorder, _IFU_PREFIX + "s1_valid"),
            "start_pc": _read_optional(
                recorder,
                _IFU_PREFIX + "s1_fetchBlock_0_startVAddr_addr",
                "Frontend_top.Frontend.inner_ifu.s1_fetchBlock_0_startVAddr_addr",
            ),
            "taken_valid": _read_optional(
                recorder, _IFU_PREFIX + "s1_fetchBlock_0_takenCfiOffset_valid"
            ),
            "taken_bits": _read_optional(
                recorder, _IFU_PREFIX + "s1_fetchBlock_0_takenCfiOffset_bits"
            ),
            "first_end_half": _read_optional(
                recorder, _IFU_PREFIX + "s1_firstEndIsHalfRvi"
            ),
            "invalid_taken": _read_optional(
                recorder, _IFU_PREFIX + "s1_invalidTaken_0"
            ),
            "fire": _read_optional(recorder, _IFU_PREFIX + "s1_fire"),
            "flush": _read_optional(recorder, _IFU_PREFIX + "s1_flush"),
        }
        if s1["valid"] == 1 and (
            s1["taken_valid"] == 1 or s1["first_end_half"] == 1
        ):
            debug_events.append(s1)
        for slot in range(_OBSERVABLE_S2_SLOTS):
            prefix = f"{_IFU_PREFIX}s2_alignedInstrVec_{slot}_"
            if _read_optional(recorder, prefix + "valid") != 1:
                continue
            pc = _read_optional(
                recorder,
                f"{_IFU_PREFIX}s2_alignedInstrPcVec_{slot}_addr",
                f"Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_{slot}_addr",
            )
            if pc is None or (int(pc) << 1) != int(debug_pc):
                continue
            debug_events.append(
                {
                    "cycle": int(env.current_cycle),
                    "stage": "s2",
                    "slot": int(slot),
                    "pc": int(pc) << 1,
                    "pred_taken": _read_optional(recorder, prefix + "isPredTaken"),
                    "invalid_taken": _read_optional(recorder, prefix + "invalidTaken"),
                    "is_rvc": _read_optional(recorder, prefix + "isRvc"),
                    "block_sel": _read_optional(recorder, prefix + "blockSel"),
                    "is_cross_block_instr": _read_optional(
                        recorder, prefix + "isCrossBlockInstr"
                    ),
                    "end_offset": _read_optional(recorder, prefix + "endOffset"),
                    "branch_type": _read_optional(
                        recorder,
                        f"{_IFU_PREFIX}s2_alignedPdInfoVec_{slot}_brAttribute_branchType",
                    ),
                    "fetch_blocks": [
                        {
                            "valid": _read_optional(
                                recorder, f"{_IFU_PREFIX}s2_fetchBlock_{block}_valid"
                            ),
                            "start_pc": (
                                lambda value: None if value is None else int(value) << 1
                            )(
                                _read_optional(
                                    recorder,
                                    f"{_IFU_PREFIX}s2_fetchBlock_{block}_startVAddr_addr",
                                )
                            ),
                            "taken_valid": _read_optional(
                                recorder,
                                f"{_IFU_PREFIX}s2_fetchBlock_{block}_takenCfiOffset_valid",
                            ),
                            "taken_bits": _read_optional(
                                recorder,
                                f"{_IFU_PREFIX}s2_fetchBlock_{block}_takenCfiOffset_bits",
                            ),
                        }
                        for block in range(2)
                    ],
                }
            )
        debug_events[:] = debug_events[-24:]
    raise AssertionError(
        {
            "reason": "directed stale prediction did not reach the V3 PredChecker bin",
            "group": str(group),
            "bin": str(name),
            "cycles": int(max_cycles),
            "backend": env.backend_model.get_stats(),
            "monitor_errors": env.monitor.get_errors(),
            "v3_debug_events": debug_events,
        }
    )


def _assert_owner_bins(env, bin_ids: tuple[str, ...]) -> None:
    recorder = env.functional_coverage
    assert recorder is not None
    for bin_id in bin_ids:
        spec = recorder.definition_by_bin_id[bin_id]
        assert recorder.key_hit(
            spec.coverage_group,
            spec.bin_name,
            coverpoint=spec.coverpoint,
        ), bin_id


def _emit_checked_owner_bins(env, bin_ids: tuple[str, ...], observations: dict) -> None:
    for bin_id in bin_ids:
        env._emit_event(
            OWNER_V3_EVENT_TYPE,
            {
                "bin_id": bin_id,
                "condition_met": True,
                "checkpoint_passed": True,
                "observations": observations,
                "producer": "test_ifu_predchecker_v3_dut",
            },
        )


@pytest.mark.funcov_bins(
    "BIN-892",
    "BIN-934",
    *_PREDICTOR_WARMUP_OWNER_BINS,
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_false_taken(env) -> None:
    _load_and_reset(env, branch_halfword=13, rvi_jal=True)
    branch_pc = _BASE + 26
    _warm_until_prediction(env, branch_pc)

    # Keep the taken prediction, but replace the RVI JAL ending at halfword 14
    # with a complete RVI Non-CFI at the same position.
    _replace_u32_while_fencei_held(
        env,
        branch_pc,
        _ADDI_X0_X0_0,
        redirect_target=_BASE,
        transaction_id="ifu_predchecker_v3_not_cfi",
    )

    _run_until_bin(env, "ifu_predchecker_v3_fault", "not_cfi_taken")
    _run_until_bin(env, "ifu_v3_pipeline_owner_model", "owner_leaf_036")
    _assert_owner_bins(env, (*_PREDICTOR_WARMUP_OWNER_BINS, "BIN-934"))
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-874")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_first_block_false_taken_clips_second_fetch(env) -> None:
    """A stale first-block prediction must clip, rather than deliver, block one."""
    # Retain the existing regression node ID while using the fully checked
    # stimulus: preserve earlier trained blocks and change only block six.
    from tests.py.jiabowen.test_ifu_first_owner_clip_v3_dut import (
        _exercise_first_block_false_taken_clip,
    )
    _exercise_first_block_false_taken_clip(env)


@pytest.mark.funcov_bins(
    "BIN-893",
    "BIN-917",
    "BIN-935",
    "BIN-988",
    "BIN-991",
    "BIN-992",
    "BIN-975",
    "BIN-948",
    *_PREDICTOR_WARMUP_OWNER_BINS,
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_invalid_taken(env) -> None:
    _load_and_reset(env)
    block_start = _BASE
    branch_pc = block_start + 30
    _warm_until_prediction(env, branch_pc)

    # Offset 15 used to end a C.J. It now points at the low half of a
    # conditional RVI branch. Conditional branches avoid the higher-priority
    # JAL/JALR/NotCFI fault classes, isolating V3 invalidTaken.
    _replace_u32_while_fencei_held(
        env,
        branch_pc,
        _BRANCH_SAME_TARGET,
        redirect_target=block_start,
        transaction_id="ifu_predchecker_v3_invalid_taken",
    )

    _run_until_bin(
        env,
        "ifu_predchecker_v3_fault",
        "invalid_taken",
        max_cycles=512,
        debug_pc=branch_pc,
    )
    _run_until_bin(
        env,
        "ifu_v3_pipeline_owner_model",
        "owner_leaf_050",
        max_cycles=32,
        debug_pc=branch_pc,
    )
    checked_invalid_owner_bins = (
        "BIN-917",
        "BIN-935",
        "BIN-988",
        "BIN-991",
        "BIN-992",
    )
    _emit_checked_owner_bins(
        env,
        checked_invalid_owner_bins,
        {
            "source_bin_id": "BIN-893",
            "branch_pc": int(branch_pc),
            "branch_instruction": int(_BRANCH_SAME_TARGET),
            "taken_end_halfword": 15,
            "higher_priority_faults_excluded": True,
            "registered_invalid_taken_observed": True,
        },
    )
    _assert_owner_bins(
        env,
        (
            *_PREDICTOR_WARMUP_OWNER_BINS,
            "BIN-975",
            "BIN-948",
            *checked_invalid_owner_bins,
        ),
    )
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-921", "BIN-940")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_invalid_taken_half_state_recovery(env) -> None:
    """Verify checker redirect half-RVI recovery on the current V3 DUT."""

    from env.model.golden_trace import GoldenTrace, TraceEntry
    from env.support.rvc_decoder import expand_rvc

    _load_and_reset(env)
    block_start = _BASE
    branch_pc = block_start + 30
    _warm_until_prediction(env, branch_pc)
    recorder = env.functional_coverage
    proof, paths = {}, {}
    entries = [TraceEntry(0, branch_pc, _BRANCH_SAME_TARGET, 4,
                          "branch", True, block_start + 64)]
    # Fixed ISA oracle for the replacement branch and unchanged training
    # loop. Predictions / observed DUT PCs never determine this trace.
    for block in [*range(1, _BLOCK_COUNT), *range(_BLOCK_COUNT)]:
        start = _BASE + block * 64
        for halfword in range(15):
            entries.append(TraceEntry(len(entries), start + 2 * halfword, _CNOP, 2))
        pc = start + 30
        target = _BASE + ((block + 1) % _BLOCK_COUNT) * 64
        entries.append(TraceEntry(len(entries), pc,
            _BRANCH_SAME_TARGET if block == 0 else _c_j(target - pc),
            4 if block == 0 else 2, "branch" if block == 0 else "jump", True, target))
    trace = GoldenTrace(entries)
    checked_arch, backend_redirects = {}, []

    def read(stem):
        from env.funcov.py.ifu.compact_funcov import _read_ifu_internal_with_path

        value, path = _read_ifu_internal_with_path(recorder, env.dut, stem)
        assert value is not None, {"missing_recovery_probe": stem}
        paths[stem] = path
        return int(value)

    def canary(stage, cycle, stems):
        from env.funcov.py.ifu.compact_funcov import _IFU_INTERNAL_PREFIXES

        samples = {}
        for stem in stems:
            expected = read(stem)
            alternatives = {}
            for prefix in _IFU_INTERNAL_PREFIXES:
                value = recorder._try_read_dut_signal(env.dut, prefix + stem)
                if value is not None:
                    assert int(value) == expected, (stem, prefix, value, expected)
                    alternatives[prefix + stem] = int(value)
            samples[stem] = dict(selected_path=paths[stem], value=expected,
                                 readable_paths=alternatives)
        proof[stage + "_canary"] = dict(cycle=cycle, samples=samples)

    def observe(cycle, _env):
        if "delivery" in proof:
            for entry in env.backend_model._cfvec_queue:
                if entry.golden_index is None or entry.path_state != "correct":
                    continue
                golden = trace.entries[entry.golden_index]
                expected = expand_rvc(golden.instr) if golden.size == 2 else golden.instr
                assert (entry.pc, entry.instr) == (golden.pc, expected)
                checked_arch[entry.golden_index] = (entry.pc, entry.instr)
        source = proof.get("source")
        if source is not None and cycle == source["cycle"] + 1:
            wb = {f: read("io_toFtq_wbRedirect_" + f) for f in (
                "valid", "bits_target", "bits_pc", "bits_ftqIdx_flag",
                "bits_ftqIdx_value", "bits_ftqOffset", "bits_canTrain",
            )}
            assert wb == dict(valid=1, bits_target=branch_pc + 2, bits_pc=block_start,
                              bits_ftqIdx_flag=source["ftq"][0], bits_ftqIdx_value=source["ftq"][1],
                              bits_ftqOffset=16, bits_canTrain=1)
            assert read("wbFirstEndHalfRvi_valid") == 1
            assert read("wbFirstEndHalfRvi_bits_pc_addr") << 1 == branch_pc
            assert read("wbFirstEndHalfRvi_bits_data") == _BRANCH_SAME_TARGET & 0xFFFF
            proof["writeback"] = dict(cycle=cycle, **wb)
        if ("writeback" in proof and "s1_canary" not in proof
                and cycle > proof["writeback"]["cycle"]
                and read("s1_valid") == 1 and read("s1_fire") == 1
                and read("s1_flush") == 0
                and read("s1_prevEndHalfRviInfo_valid") == 1
                and read("s1_prevEndHalfRviInfo_bits_pc_addr") << 1 == branch_pc
                and read("s1_fetchBlock_0_startVAddr_addr") << 1 == branch_pc + 2):
            lane = read("s1_prevIBufEnqPtrDup_dup_0_value") & 3
            assert read(f"s1_alignedInstrVec_{lane}_data") == _BRANCH_SAME_TARGET
            assert read(f"s1_alignedInstrPcVec_{lane}_addr") << 1 == branch_pc
            assert read(f"s1_alignedPdInfoVec_{lane}_brAttribute_branchType") == 1
            canary("s1", cycle, ["_s1_alignedInstrValid_T",
                "s1_prevEndHalfRviInfo_bits_data", "s1_prevEndHalfRviInfo_bits_pc_addr",
                f"s1_alignedInstrPcVec_{lane}_addr", f"s1_baseInstrData_{lane}",
                f"s1_alignedInstrVec_{lane}_data", f"s1_alignedInstrVec_{lane}_isRvc",
                f"s1_alignedPdInfoVec_{lane}_brAttribute_branchType"])
        if read("s2_valid_valid") != 1 or read("s2_flush") != 0:
            return
        for slot in range(35):
            prefix = f"s2_alignedInstrVec_{slot}_"
            if read(prefix + "valid") != 1 and read(prefix + "invalidTaken") != 1:
                continue
            if read(f"s2_alignedInstrPcVec_{slot}_addr") << 1 != branch_pc:
                continue
            if read(prefix + "data") != _BRANCH_SAME_TARGET:
                continue
            if read(prefix + "invalidTaken") == 1 and "source" not in proof:
                assert read(prefix + "isPredTaken") == 1
                assert read(prefix + "valid") == 0
                assert read(prefix + "blockSel") == read(prefix + "isCrossBlockInstr") == 0
                proof["source"] = dict(cycle=cycle, slot=slot,
                    ftq=[read(f"s2_fetchBlock_0_ftqIdx_{f}") for f in ("flag", "value")])
            elif "writeback" in proof and "delivery" not in proof and read("s2_fire") == 1:
                from env.support.pc_utils import fold_pc

                assert read(prefix + "valid") == 1 and read(prefix + "invalidTaken") == 0
                assert read(prefix + "blockSel") == read(prefix + "isCrossBlockInstr") == 0
                assert read("io_toIBuffer_valid") == read("io_toIBuffer_ready") == 1
                assert (read("io_toIBuffer_bits_enqEnable") >> slot) & 1
                assert read(f"io_toIBuffer_bits_instrs_{slot}") == _BRANCH_SAME_TARGET
                assert read(f"io_toIBuffer_bits_foldpc_{slot}") == fold_pc(branch_pc)
                assert read(f"io_toIBuffer_bits_isRvc_{slot}") == 0
                # The saved-half instruction ends at offset 0 of the new
                # recovery block, unlike the original writeback offset 16.
                assert read(prefix + "endOffset") == 0
                assert read(f"io_toIBuffer_bits_instrEndOffset_{slot}_offset") == 0
                for field, expected in (("isRVC", 0),
                                        ("brAttribute_branchType", 1),
                                        ("brAttribute_rasAction", 0)):
                    assert read(f"s2_alignedPdInfoVec_{slot}_{field}") == expected
                assert read(f"s2_alignedJumpOffsetVec_{slot}_addr") == 17  # BEQ +34B
                ftq = [read(f"s2_fetchBlock_0_ftqIdx_{f}") for f in ("flag", "value")]
                assert [read(f"io_toIBuffer_bits_ftqPtr_{slot}_{f}") for f in ("flag", "value")] == ftq
                canary("s2", cycle, [prefix + "endOffset",
                    f"s2_alignedPdInfoVec_{slot}_isRVC",
                    f"s2_alignedPdInfoVec_{slot}_brAttribute_branchType",
                    f"s2_alignedPdInfoVec_{slot}_brAttribute_rasAction",
                    f"s2_alignedJumpOffsetVec_{slot}_addr",
                    f"io_toIBuffer_bits_instrs_{slot}", f"io_toIBuffer_bits_foldpc_{slot}",
                    f"io_toIBuffer_bits_ftqPtr_{slot}_value"])
                proof["delivery"] = dict(cycle=cycle, slot=slot, ftq=ftq,
                    monitor_start=len(env.monitor.observations))
                # Attach before this restored S2 window reaches IBuffer.
                env.backend_model.set_golden_trace(trace)

    def observe_backend_input(cycle, _env):
        if "delivery" not in proof:
            return
        prefix = "io_backend_toFtq_redirect_"

        def port(stem):
            signal = getattr(env.dut, prefix + stem, None)
            assert signal is not None, {"missing_backend_probe": prefix + stem}
            paths[prefix + stem] = prefix + stem
            return int(signal.value)

        if port("valid") != 1:
            return
        record = dict(cycle=cycle, pc=port("bits_pc"), target=port("bits_target"),
                      ftq=[port("bits_ftqIdx_flag"), port("bits_ftqIdx_value")],
                      offset=port("bits_ftqOffset"), level=port("bits_level"))
        assert record["pc"] == branch_pc and record["target"] == block_start + 64
        assert record["ftq"] == proof["delivery"]["ftq"]
        assert record["offset"] == 0 and record["level"] == 0
        backend_redirects.append(record)

    env.register_cycle_observer(observe)
    env.register_pre_drive_cycle_observer(observe_backend_input)
    _replace_u32_while_fencei_held(
        env,
        branch_pc,
        _BRANCH_SAME_TARGET,
        redirect_target=block_start,
        transaction_id="ifu_predchecker_v3_invalid_taken_half_recovery",
    )

    _run_until_bin(
        env,
        "ifu_v3_pipeline_owner_model",
        "owner_leaf_050",
        max_cycles=512,
        debug_pc=branch_pc,
    )

    recorder = env.functional_coverage
    assert recorder is not None
    observed = []
    for _ in range(32):
        env.step(1)
        observed.append(
            {
                "cycle": int(env.current_cycle),
                "s0_fire": _read_optional(recorder, _IFU_PREFIX + "s0_fire"),
                "s1_valid": _read_optional(recorder, _IFU_PREFIX + "s1_valid"),
                "s1_half_valid": _read_optional(
                    recorder, _IFU_PREFIX + "s1_prevEndHalfRviInfo_valid"
                ),
                "s1_half_pc": _read_optional(
                    recorder, _IFU_PREFIX + "s1_prevEndHalfRviInfo_bits_pc_addr"
                ),
                "s1_half_data": _read_optional(
                    recorder, _IFU_PREFIX + "s1_prevEndHalfRviInfo_bits_data"
                ),
                "s1_ptr": _read_optional(
                    recorder, _IFU_PREFIX + "s1_prevIBufEnqPtrDup_dup_0_value"
                ),
                "s1_lane0_data": _read_optional(
                    recorder, _IFU_PREFIX + "s1_alignedInstrVec_0_data"
                ),
                "s1_lane0_pc": _read_optional(
                    recorder, _IFU_PREFIX + "s1_alignedInstrPcVec_0_addr"
                ),
                "s1_lane0_is_rvc": _read_optional(
                    recorder, _IFU_PREFIX + "s1_alignedInstrVec_0_isRvc"
                ),
                "s1_lanes": [
                    {
                        "pc": _read_optional(
                            recorder, _IFU_PREFIX + f"s1_alignedInstrPcVec_{lane}_addr"
                        ),
                        "data": _read_optional(
                            recorder, _IFU_PREFIX + f"s1_alignedInstrVec_{lane}_data"
                        ),
                        "is_rvc": _read_optional(
                            recorder, _IFU_PREFIX + f"s1_alignedInstrVec_{lane}_isRvc"
                        ),
                    }
                    for lane in range(4)
                ],
            }
        )

    recovery = [item for item in observed if item["s1_half_valid"] == 1]
    assert recovery, observed
    assert any(item["s0_fire"] == 1 for item in observed)
    assert env.functional_coverage.key_hit(
        "ifu_v3_pipeline_owner_model", "owner_leaf_023"
    )
    for _ in range(512):
        if trace.cursor >= 18 and set(range(18)) <= checked_arch.keys():
            break
        env.step(1)
    recorder.risk_observations.append(dict(event="bin940_independent_delivery_checkpoint",
        proof=proof, signal_paths=paths, trace_cursor=trace.cursor,
        checked_arch=checked_arch, backend_redirects=backend_redirects))
    assert {"source", "writeback", "s1_canary", "s2_canary", "delivery"} <= proof.keys(), proof
    assert proof["s1_canary"]["cycle"] + 1 == proof["s2_canary"]["cycle"]
    assert trace.cursor >= 18 and set(range(18)) <= checked_arch.keys()
    assert len(backend_redirects) == 1, backend_redirects
    delivered = env.monitor.observations[proof["delivery"]["monitor_start"]:]
    branch_index = next((i for i, item in enumerate(delivered)
                         if item.pc == branch_pc and item.instr == _BRANCH_SAME_TARGET), None)
    assert branch_index is not None and branch_index + 1 < len(delivered)
    # Speculative fallthrough at PC+4 is legal before backend recovery;
    # the upper half at PC+2 must never be delivered as an extra instruction.
    assert all(item.pc != branch_pc + 2 for item in delivered)
    recovered = [item for item in delivered if item.cycle > backend_redirects[0]["cycle"]]
    assert [item.pc for item in recovered[:15]] == [block_start + 64 + 2 * i for i in range(15)]
    assert all(item.instr == _ADDI_X0_X0_0 and item.is_rvc for item in recovered[:15])
    assert env.functional_coverage.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_042")
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-824")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_invalid_taken_fetch_exception_priority(env) -> None:
    _load_and_reset(env)
    block_start = _BASE + 2 * _BLOCK_BYTES
    branch_pc = block_start + 30
    _warm_until_prediction(env, branch_pc)

    env.backend_model.set_can_accept(0)
    try:
        env.step(2)
        env.memory.write_u32(branch_pc, _BRANCH_SAME_TARGET)
        env.icache_agent.inject_response_fault_at(block_start, corrupt=1)
        env.monitor.clear()
        _pulse_fencei(
            env,
            target_pc=_BASE,
            transaction_id="ifu_invalid_taken_fetch_exception_priority_fence",
        )
        _run_until_bin(
            env,
            "ifu_invalid_taken_exception",
            "observed",
            max_cycles=2048,
            debug_pc=branch_pc,
        )
    finally:
        env.backend_model.set_can_accept(1)
    assert int(env.icache_agent.get_stats()["corrupt_resp_count"]) == 1
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins(
    "BIN-976",
    "BIN-980",
    "BIN-985",
    "BIN-933",
    "BIN-886",
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_cfi_width_and_position_faults(env) -> None:
    """Exercise real JALR/Non-CFI faults at compressed and block-tail positions.

    The predictor is deliberately left cold for the RVC JALR case.  For the
    position-15 Non-CFI case we train block1 taken at offset 0, replace 0x5e
    with a 32-bit ADDI while fence.i is held, and redirect to 0x100.  The
    post-fence ICache miss holds the following 0x3e request long enough for
    the PNR gate to admit a real (17,1) two-fetch window.
    """

    _load_and_reset(env, branch_halfword=13)
    rvc_jalr_pc = _BASE + 26
    env.memory.write_u32(rvc_jalr_pc, _C_JALR_X1 | (_CNOP << 16))
    env.monitor.clear()
    _pulse_fencei(
        env,
        target_pc=_BASE,
        transaction_id="ifu_predchecker_v3_rvc_jalr",
        redirect_delay_cycles=8,
    )
    _run_until_bin(
        env,
        "ifu_v3_boundary_owner_model",
        "owner_leaf_082",
        max_cycles=1024,
        debug_pc=rvc_jalr_pc,
    )
    assert env.functional_coverage.key_hit(
        "ifu_v3_boundary_owner_model", "owner_leaf_082"
    )

    rvi_tail_pc = _load_cross_block_second_start_taken_training_and_reset(env)
    _warm_until_second_start_taken_training_prediction(env)
    _replace_u32s_while_fencei_held(
        env,
        ((rvi_tail_pc, _ADDI_X0_X0_0),),
        redirect_target=_BASE + _CROSS_TRAIN_LONG_BLOCK_OFFSET,
        transaction_id="ifu_predchecker_v3_rvi_not_cfi_pos15",
    )
    assert not env.monitor.get_errors()
    _run_until_bin(
        env,
        "ifu_v3_boundary_owner_model",
        "owner_leaf_087",
        max_cycles=2048,
        debug_pc=rvi_tail_pc,
    )
    assert env.functional_coverage.key_hit(
        "ifu_v3_boundary_owner_model", "owner_leaf_087"
    )
    # Keep the waveform open through the registered checkerRedirect edge and
    # the following cycle so the independent FST postgate can replay it.
    env.step(2)

    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-986")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_rvc_not_cfi_taken(env) -> None:
    _load_and_reset(env, branch_halfword=13)
    branch_pc = _BASE + 26
    _warm_until_prediction(env, branch_pc)
    _replace_u32_while_fencei_held(
        env,
        branch_pc,
        _CNOP | (_CNOP << 16),
        redirect_target=_BASE,
        transaction_id="ifu_predchecker_v3_rvc_not_cfi",
    )
    _run_until_bin(
        env, "ifu_v3_boundary_owner_model", "owner_leaf_088", max_cycles=1024
    )
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-963")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_illegal_rvc_cacheable(env) -> None:
    _load_and_reset(env, branch_halfword=13)
    illegal_pc = _BASE + 26
    _warm_until_prediction(env, illegal_pc)
    _replace_u32_while_fencei_held(
        env,
        illegal_pc,
        0x00000000,
        redirect_target=_BASE,
        transaction_id="ifu_predchecker_illegal_rvc",
    )
    _run_until_bin(
        env, "ifu_v3_boundary_owner_model", "owner_leaf_065", max_cycles=1024
    )
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-432")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_fetch_exception_over_illegal_rvc(env) -> None:
    """A fetch fault wins over illegal-RVC expansion in the same IFU slot."""

    _load_and_reset(env, branch_halfword=13)
    illegal_pc = _BASE
    env.memory.write_u32(illegal_pc, 0)
    env.icache_agent.inject_response_fault_at(_BASE, corrupt=1)
    env.backend_model.set_can_accept(0)
    try:
        env.monitor.clear()
        _pulse_fencei(
            env,
            target_pc=_BASE,
            transaction_id="ifu_predchecker_fetch_exception_over_illegal_rvc",
        )
        _run_until_bin(
            env,
            "ifu_rvc_exception",
            "fetch_exception_over_illegal_rvc",
            max_cycles=2048,
            debug_pc=illegal_pc,
        )
    finally:
        env.backend_model.set_can_accept(1)
    assert int(env.icache_agent.get_stats()["corrupt_resp_count"]) == 1
    assert not env.functional_coverage.key_hit(
        "ifu_rvc_exception", "illegal_rvc"
    )
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-976")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_rvi_jal_cross_block_not_taken(env) -> None:
    """A cross-block RVI JAL at 0x5e is predicted not taken.

    Block0 (0x3e) is a 17-halfword fall-through and block1 (0x60) is trained
    taken at offset 10.  The replacement at 0x5e occurs while fence.i is held;
    the fence.i redirect targets the trained 0x100 return block.  Its
    post-invalidate ICache miss stalls the next request until the PNR gate
    admits a real (17,11) two-fetch window, so the cross-block JAL is seen
    with isCrossBlockInstr=1 and isPredTaken=0.
    """

    static_jal = _jal_x0(
        _CROSS_TRAIN_LONG_BLOCK_OFFSET - _CROSS_TRAIN_RVI_OFFSET
    )
    branch_pc = _load_cross_block_not_taken_training_and_reset(env)
    _warm_until_cross_training_window(env)
    _replace_u32s_while_fencei_held(
        env,
        ((branch_pc, static_jal),),
        redirect_target=_BASE + _CROSS_TRAIN_LONG_BLOCK_OFFSET,
        transaction_id="ifu_predchecker_v3_rvi_jal_cross_block",
    )
    assert not env.monitor.get_errors()
    _run_until_bin(
        env,
        "ifu_v3_boundary_owner_model",
        "owner_leaf_078",
        max_cycles=2048,
        debug_pc=branch_pc,
    )
    assert env.functional_coverage.key_hit(
        "ifu_v3_boundary_owner_model", "owner_leaf_078"
    )
    # Keep the waveform open through the registered checkerRedirect edge and
    # the following cycle so the independent FST postgate can replay it.
    env.step(2)
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-982")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_fe_ifu_predchecker_rvi_jalr_cross_block_not_taken(env) -> None:
    """A cross-block non-return RVI JALR at 0x5e is predicted not taken.

    The replacement uses x0 as rs1 so it is Indirect/None and not a return.
    Block1's trained taken offset remains on the later C.J, leaving the
    cross-block RVI JALR with isPredTaken=0.  The fence.i redirect targets the
    trained 0x100 return block so the post-invalidate miss yields a real
    (17,11) two-fetch window before any retraining.
    """

    branch_pc = _load_cross_block_not_taken_training_and_reset(env)
    _warm_until_cross_training_window(env)
    _replace_u32s_while_fencei_held(
        env,
        ((branch_pc, _JALR_X0_X0_0),),
        redirect_target=_BASE + _CROSS_TRAIN_LONG_BLOCK_OFFSET,
        transaction_id="ifu_predchecker_v3_rvi_jalr_cross_block",
    )
    assert not env.monitor.get_errors()
    _run_until_bin(
        env,
        "ifu_v3_boundary_owner_model",
        "owner_leaf_084",
        max_cycles=2048,
        debug_pc=branch_pc,
    )
    assert env.functional_coverage.key_hit(
        "ifu_v3_boundary_owner_model", "owner_leaf_084"
    )
    # Keep the waveform open through the registered checkerRedirect edge and
    # the following cycle so the independent FST postgate can replay it.
    env.step(2)
    assert not env.monitor.get_errors()
