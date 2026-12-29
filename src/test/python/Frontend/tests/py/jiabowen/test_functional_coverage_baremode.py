from __future__ import annotations

import os
from typing import Iterable

import pytest


from env.model.ifu_reference_model import IFUFetchMonitorAdapter, SequentialIFUReferenceModel
from env.sequences import BaremodeSequentialIFUScenario, CheckPcSequence, InjectRedirectSequence, LoadProgramSequence, RunUntilCommitSequence
from env.core.transactions import CommitTarget, PcSequenceExpectation, ProgramImage, RedirectTxn
from tests.py.support.dut_support import DutSignals


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_BASE = 0x80000000
_MMIO_BASE = 0x1000
_NOP = 0x00000013


def _instructions_to_bytes(instructions: Iterable[int]) -> bytes:
    buf = bytearray()
    for instr in instructions:
        buf.extend((int(instr) & 0xFFFFFFFF).to_bytes(4, "little"))
    return bytes(buf)


def _program_image(instructions: Iterable[int], base_addr: int = _BASE) -> ProgramImage:
    return ProgramImage(payload=_instructions_to_bytes(instructions), base_addr=base_addr)


def _cacheable_stream_image(base_addr: int = _BASE) -> ProgramImage:
    payload = bytearray()

    def rvc(value: int = 0x0001) -> None:
        payload.extend(int(value & 0xFFFF).to_bytes(2, "little"))

    def rvi(value: int = _NOP) -> None:
        payload.extend(int(value & 0xFFFFFFFF).to_bytes(4, "little"))

    # Keep the mixed-width stream in one cacheline before the CFI sequence.
    rvc()
    rvc()
    rvi()
    rvi()
    rvc()
    rvi()
    rvc()
    while len(payload) < 32:
        rvc()

    branch_pc = int(base_addr) + len(payload)
    rvi(_bne(0, 0, 8))
    rvi()
    jal_pc = int(base_addr) + len(payload)
    rvi(_jal(0, 8))
    rvi()  # stale fall-through slot; direct JAL must redirect before delivery.
    assert int(base_addr) + len(payload) == jal_pc + 8
    rvi()
    rvi()
    return ProgramImage(payload=bytes(payload), base_addr=base_addr)


def _jal(rd: int, offset: int) -> int:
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
    imm = offset & 0x1FFF
    return (
        (((imm >> 12) & 0x1) << 31)
        | (((imm >> 5) & 0x3F) << 25)
        | (rs2 << 20)
        | (rs1 << 15)
        | (0x1 << 12)
        | (((imm >> 1) & 0xF) << 8)
        | (((imm >> 11) & 0x1) << 7)
        | 0x63
    )


def _load_nop_program(env, words: int = 256, base_addr: int = _BASE) -> None:
    LoadProgramSequence(image=_program_image([_NOP] * int(words), base_addr=base_addr), step_cycles=1).run(env)


def _warmup_commits(env, target_count: int = 4, max_cycles: int = 3000) -> int:
    return RunUntilCommitSequence(
        target=CommitTarget(target_count=int(target_count), max_cycles=int(max_cycles)),
    ).run(env)


def _queue_backend_fault_redirect(env, *, target_pc: int, **fault_bits: int) -> None:
    redirect_context = env.backend_model._latest_non_stale_redirect_drive_context()
    if redirect_context is None:
        raise AssertionError("backend-fault redirect requires a non-stale FTQ drive context")
    payload_extra = {
        "pc": int(redirect_context["pc"]),
        "ftq_flag": int(redirect_context["ftq_flag"]),
        "ftq_value": int(redirect_context["ftq_value"]),
        "ftq_offset": int(redirect_context["ftq_offset"]),
        "is_rvc": int(redirect_context.get("is_rvc", 0)),
        **fault_bits,
    }
    env.backend_model._queue_redirect_event(
        target_pc=int(target_pc),
        reason="backend_fault",
        delay_cycles=1,
        flush_on_drive=False,
        payload_extra=payload_extra,
    )


@pytest.mark.funcov_bins(
    "BIN-401",
    "BIN-404",
    "BIN-408",
    "BIN-413",
    "BIN-601",
    "BIN-604",
    "BIN-615",
    "BIN-622",
    "BIN-630",
    "BIN-631",
    "BIN-633",
    "BIN-650",
    "BIN-651",
    "BIN-652",
    "BIN-662",
    "BIN-665",
    "BIN-669",
    "BIN-670",
    "BIN-671",
    "BIN-684",
    "BIN-687",
    "BIN-695",
    "BIN-696",
    "BIN-701",
    "BIN-713",
    "BIN-714",
    "BIN-717",
    "BIN-718",
    "BIN-719",
    "BIN-721",
    "BIN-722",
    "BIN-723",
    "BIN-724",
    "BIN-732",
    "BIN-755",
    "BIN-764",
    "BIN-766",
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_seq_icache_basic_pilot(env):
    scenario = BaremodeSequentialIFUScenario(base_addr=_BASE, words=128, expected_fetches=4)
    LoadProgramSequence(image=scenario.program_image(), step_cycles=1).run(env)
    commits = _warmup_commits(env, target_count=4)
    txns = IFUFetchMonitorAdapter().from_env(env)
    ifu_result = SequentialIFUReferenceModel(expected_pcs=scenario.expected_pcs()).compare(txns)

    assert commits >= 4
    ifu_result.assert_passed()
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_mmio_uncache_redirect_pilot(env):
    _load_nop_program(env, words=128)
    commits = _warmup_commits(env, target_count=4)

    env.backend_model.inject_redirect(_MMIO_BASE, "ctrl_redirect")
    env.step(24)

    assert commits >= 4
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_backend_memvio_redirect_pilot(env):
    _load_nop_program(env, words=128)
    commits = _warmup_commits(env, target_count=4)

    redirected = InjectRedirectSequence(
        txn=RedirectTxn(
            target_pc=_BASE + 0x80,
            reason="memVio",
            max_cycles=200,
        )
    ).run(env)

    assert commits >= 4
    assert redirected is True
    assert CheckPcSequence(PcSequenceExpectation(expected_pcs=(_BASE + 0x80,), max_cycles=400)).run(env)
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_backend_interrupt_redirect_pilot(env):
    _load_nop_program(env, words=128)
    commits = _warmup_commits(env, target_count=4)

    redirected = InjectRedirectSequence(
        txn=RedirectTxn(
            target_pc=_BASE + 0xA0,
            reason="interrupt",
            max_cycles=200,
        )
    ).run(env)

    assert commits >= 4
    assert redirected is True
    assert CheckPcSequence(PcSequenceExpectation(expected_pcs=(_BASE + 0xA0,), max_cycles=400)).run(env)
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_backend_ipf_redirect_pilot(env):
    _load_nop_program(env, words=128)
    commits = _warmup_commits(env, target_count=4)

    _queue_backend_fault_redirect(env, target_pc=_BASE + 0xC0, backend_ipf=1)
    env.step(30)

    assert commits >= 4
    assert CheckPcSequence(PcSequenceExpectation(expected_pcs=(_BASE + 0xC0,), max_cycles=400)).run(env)
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-762")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_backend_iaf_redirect_pilot(env):
    _load_nop_program(env, words=128)
    commits = _warmup_commits(env, target_count=4)

    _queue_backend_fault_redirect(env, target_pc=_BASE + 0xE0, backend_iaf=1)
    env.step(30)

    assert commits >= 4
    assert CheckPcSequence(PcSequenceExpectation(expected_pcs=(_BASE + 0xE0,), max_cycles=400)).run(env)
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_backend_igpf_redirect_pilot(env):
    _load_nop_program(env, words=128)
    commits = _warmup_commits(env, target_count=4)

    _queue_backend_fault_redirect(env, target_pc=_BASE + 0x100, backend_igpf=1)
    env.step(30)

    assert commits >= 4
    assert CheckPcSequence(PcSequenceExpectation(expected_pcs=(_BASE + 0x100,), max_cycles=400)).run(env)
    assert not env.monitor.get_errors()


def _check_nop_backpressure(env, cycles: int) -> None:
    """Check the single-block NOP stream through a full-width output stall."""
    probes = DutSignals(env)
    # DefaultConfig: IBuffer Size, DecodeWidth and one 64-byte block of RVI NOPs.
    depth, decode_width, block_words = 48, 8, 64 // 4

    def read(name):
        value = probes._try_read_dut_signal(env.dut, name)
        assert value is not None, (env.current_cycle, name)
        return int(value)

    def ib(name):
        return read("inner_ibuffer.io_" + name)

    def predict(count, incoming, num_out):
        following = count + incoming - num_out
        assert 0 <= following <= depth
        return following, int(ib("in_bits_prevInstrCount") < depth - following)

    head = held_input = None
    expected_count, expected_ready = predict(
        read("Frontend_top.Frontend.inner_ibuffer.numValid"),
        ib("in_bits_enqEnable").bit_count() if ib("in_valid") and ib("in_ready") else 0,
        read("Frontend_top.Frontend.inner_ibuffer.numOut"),
    )
    blocked = received = 0
    drain_end = None
    env.backend_model.set_can_accept(0)
    try:
        # One drive can be pending. Bound recovery by the output registers,
        # the queue capacity and the one block held upstream.
        max_drain = (decode_width + depth + block_words) // decode_width
        for tick in range(cycles + 1 + max_drain):
            if tick == cycles:
                env.backend_model.set_can_accept(1)
            env.step(1)
            decode = read("Frontend_top.io_backend_toIBuf_decodeCanAccept")
            assert not ib("flush") and not read("Frontend_top.io_backend_toIBuf_resumingVType")
            count = read("Frontend_top.Frontend.inner_ibuffer.numValid")
            num_out = read("Frontend_top.Frontend.inner_ibuffer.numOut")
            ready = ib("in_ready")
            assert (count, ready) == (expected_count, expected_ready), (tick, count, ready)
            if tick == 0 and decode:
                incoming = ib("in_bits_enqEnable").bit_count() if ib("in_valid") and ready else 0
                expected_count, expected_ready = predict(count, incoming, num_out)
                continue
            if head is None:
                head = env.observed_cfvec_pc(0)
                assert head >= _BASE and (head - _BASE) % 4 == 0
            if decode:
                assert blocked == cycles and num_out == decode_width, (tick, blocked, num_out)
            else:
                assert drain_end is None and num_out == 0
                blocked += 1

            for i in range(decode_width):
                lane = f"io_backend_cfVec_{i}_"
                assert read(lane + "valid") == 1
                pc = env.observed_cfvec_pc(i)
                assert pc == head + 4 * i, (tick, i, hex(pc), hex(head))
                assert read(lane + "bits_instr") == _NOP and not read(lane + "bits_isRvc")

            # Eight entries are already in the output registers. The next
            # offered block must follow both those and the queued entries.
            incoming = 0
            offered = ib("in_valid")
            assert offered == read("Frontend_top.Frontend.inner_ifu.s2_valid_valid")
            assert read("Frontend_top.Frontend.inner_ifu.s2_fire") == (offered & ready)
            if offered:
                assert ib("in_bits_prevInstrCount") == block_words
                assert ib("in_bits_valid") == ib("in_bits_enqEnable") == (1 << block_words) - 1
                block = head + 4 * (decode_width + count)
                assert held_input is None or block == held_input
                for i in range(block_words):
                    addr = read(f"Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_{i}_addr")
                    assert addr << 1 == block + 4 * i, (tick, i, hex(addr << 1), hex(block))
                if ready:
                    incoming = block_words
                    received += int(not decode)
                    held_input = None
                else:
                    held_input = block
            else:
                assert held_input is None, "blocked input disappeared before acceptance"

            if not decode and blocked == cycles:
                # DLV-IB-FLOW-014 requires multiple batches during the stall.
                assert received >= 2 and not ready and held_input is not None
                assert depth - count <= ib("in_bits_prevInstrCount")
                drain_end = held_input + 4 * block_words
            expected_count, expected_ready = predict(count, incoming, num_out)
            if decode:
                head += 4 * decode_width
                if head == drain_end:
                    break
        else:
            raise AssertionError(("held block did not drain", head, drain_end))
    finally:
        env.backend_model.set_can_accept(1)


@pytest.mark.funcov_tps("DLV-IB-FLOW-014", "DLV-IB-FLOW-015", "DLV-IB-FLOW-016")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_backend_short_backpressure_pilot(env):
    _load_nop_program(env, words=512)
    commits_before = _warmup_commits(env, target_count=4)

    _check_nop_backpressure(env, 16)

    commits_after = _warmup_commits(env, target_count=4)

    assert commits_before >= 4
    assert commits_after >= 4
    assert not env.monitor.get_errors()


@pytest.mark.funcov_tps("DLV-IB-FLOW-014", "DLV-IB-FLOW-015", "DLV-IB-FLOW-016")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_queue_near_full_backpressure_pilot(env):
    _load_nop_program(env, words=2048)
    commits_before = _warmup_commits(env, target_count=4)

    _check_nop_backpressure(env, 192)
    commits_after = _warmup_commits(env, target_count=4, max_cycles=6000)

    assert commits_before >= 4
    assert commits_after >= 4
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins(
    "BIN-817",
    "BIN-818",
    "BIN-819",
    "BIN-820",
    "BIN-821",
    "BIN-822",
    "BIN-823",
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_cacheable_stream_delivery_pilot(env):
    LoadProgramSequence(image=_cacheable_stream_image(), step_cycles=0).run(env)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)

    from env.funcov.py.ifu.compact_funcov import _read_ifu_internal_with_path

    recorder = DutSignals(env)
    commits_before_block = int(env.backend_model.get_stats()["commit_count"])
    env.backend_model.set_can_accept(0)

    def read_ifu(stem: str) -> tuple[int, str]:
        value, path = _read_ifu_internal_with_path(recorder, env.dut, stem)
        assert value is not None and path is not None, {"missing_native_ifu_probe": stem}
        return int(value), str(path)

    def require_blocked(*, allow_pending_drive: bool = False) -> bool:
        native_accept = recorder._try_read_dut_signal(
            env.dut, "Frontend_top.io_backend_toIBuf_decodeCanAccept"
        )
        command_accept = int(env.dut.io_backend_toIBuf_decodeCanAccept.value)
        stats = env.backend_model.get_stats()
        assert native_accept in {0, 1} and command_accept in {0, 1}, {
            "reason": "backend accept probes are missing or non-boolean",
            "native_accept": native_accept,
            "command_accept": command_accept,
            "cycle": int(env.current_cycle),
        }
        assert stats["can_accept"] == 0, {
            "reason": "backend pressure was not requested", "cycle": int(env.current_cycle),
            "backend": stats,
        }
        assert int(stats["commit_count"]) == commits_before_block, {
            "reason": "backend committed before pressure release", "cycle": int(env.current_cycle),
            "commits_before_block": commits_before_block, "backend": stats,
        }
        if allow_pending_drive and (command_accept, native_accept) == (0, 1):
            # Drive is committed after the current rise evaluation. It becomes
            # effective-native at the next rise, and this grace cannot repeat.
            return False
        assert command_accept == native_accept == 0, {
            "reason": "backend pressure did not become effective-native",
            "native_accept": native_accept,
            "command_accept": command_accept,
            "cycle": int(env.current_cycle),
            "backend": stats,
        }
        return True

    # Wait through reset/startup until *real* cacheable payload enters IBuffer.
    # A fixed delay immediately after initialize can end before the first fetch.
    loaded = None
    pressure_effective_cycle = None
    pending_drive_cycles = 0
    for _ in range(6000):
        env.step(1)
        if pressure_effective_cycle is None:
            pressure_ready = require_blocked(allow_pending_drive=pending_drive_cycles == 0)
            if not pressure_ready:
                pending_drive_cycles += 1
                continue
            pressure_effective_cycle = int(env.current_cycle)
        else:
            require_blocked()
        valid, _ = read_ifu("io_toIBuffer_valid")
        ready, _ = read_ifu("io_toIBuffer_ready")
        if valid != 1 or ready != 1:
            continue
        enq, enq_path = read_ifu("io_toIBuffer_bits_enqEnable")
        valid_mask, valid_path = read_ifu("io_toIBuffer_bits_valid")
        if enq == 0:
            continue
        assert enq & ~valid_mask == 0
        assert read_ifu("s2_useUncacheFetch")[0] == 0
        exception_mask, exception_path = read_ifu("io_toIBuffer_bits_exceptionMask")
        assert exception_mask & enq & valid_mask == 0
        slots = [slot for slot in range(36) if enq & valid_mask & (1 << slot)]
        assert len(slots) >= 2
        payload = []
        for index, slot in enumerate(slots[:2]):
            pc, pc_path = read_ifu(f"s2_alignedInstrPcVec_{slot}_addr")
            instr, instr_path = read_ifu(f"io_toIBuffer_bits_instrs_{slot}")
            is_rvc, rvc_path = read_ifu(f"io_toIBuffer_bits_isRvc_{slot}")
            assert pc << 1 == _BASE + 2 * index
            assert instr == _NOP and is_rvc == 1
            payload.append({"slot": slot, "pc": pc << 1, "instr": instr, "is_rvc": is_rvc,
                            "signal_paths": [pc_path, instr_path, rvc_path]})
        loaded = {"cycle": int(env.current_cycle), "enq_enable": enq, "valid_mask": valid_mask,
                  "exception_mask": exception_mask, "payload": payload,
                  "signal_paths": [enq_path, valid_path, exception_path]}
        break
    assert loaded is not None, "no real cacheable payload entered IBuffer while backend was blocked"
    # Keep pressure for a full 32 cycles after physical payload is present.
    for _ in range(32):
        env.step(1)
        require_blocked()
    assert pressure_effective_cycle is not None
    env._emit_event("ifu.cacheable_stream_loaded_backpressure", {
        "source": loaded, "release_cycle": int(env.current_cycle),
        "loaded_hold_cycles": 32, "commits_before_release": commits_before_block,
        "pressure_effective_cycle": pressure_effective_cycle,
        "pending_drive_cycles": pending_drive_cycles,
        "can_accept_signal_path": "Frontend_top.io_backend_toIBuf_decodeCanAccept",
    })
    env.backend_model.set_can_accept(1)
    commits = _warmup_commits(env, target_count=14, max_cycles=5000)

    assert commits >= 14
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-415")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_direct_jmp_coverage_pilot(env):
    prog = [_NOP] * 64
    prog[0] = _jal(0, 8)

    LoadProgramSequence(image=_program_image(prog), step_cycles=0).run(env)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)
    commits = _warmup_commits(env, target_count=4)

    assert commits >= 4
    assert env.branch_checker.get_stats()["by_type"]["jump"] >= 1
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-414")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_baremode_cond_nt_coverage_pilot(env):
    prog = [_NOP] * 64
    prog[0] = _bne(0, 0, 8)

    LoadProgramSequence(image=_program_image(prog), step_cycles=0).run(env)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)
    commits = _warmup_commits(env, target_count=4)

    assert commits >= 4
    assert env.branch_checker.get_stats()["by_type"]["branch"] >= 1
    assert not env.monitor.get_errors()
